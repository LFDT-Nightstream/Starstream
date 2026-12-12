import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { checkedProgram } from "../../starstream-krs/typecheck/run";
import { auditBindings } from "./interface";

const source = join(import.meta.dir, "context.star");
const casesDir = join(import.meta.dir, "cases");
const refusedDir = join(import.meta.dir, "refused");

const i64Minimum = -(1n << 63n);
const i64Maximum = (1n << 63n) - 1n;

type Action = { name: string; arguments: number[] };
type Reply =
  | { Result: { id: number; value: bigint | boolean } }
  | { Failed: { id: number; reason: string } };
type CaseSpec = {
  dir: "cases" | "refused";
  id: string;
  foundBy: string;
  reason: string;
  actions: Action[];
  replies: Reply[];
  expectRefused?: string;
};

const specs: CaseSpec[] = [
  {
    dir: "cases",
    id: "read-height",
    foundBy: "starstream-to-wasm/wit/cardano.wit",
    reason: "Check aliased block-height call and exact signed 64-bit precision above JS safe integer range.",
    actions: [{ name: "height_value", arguments: [] }],
    replies: [{ Result: { id: 0, value: 9007199254740993n } }],
  },
  {
    dir: "cases",
    id: "read-height-minimum",
    foundBy: "starstream-to-wasm/wit/cardano.wit",
    reason: "Check aliased block-height call preserves exact i64 minimum (-2^63).",
    actions: [{ name: "height_value", arguments: [] }],
    replies: [{ Result: { id: 0, value: i64Minimum } }],
  },
  {
    dir: "cases",
    id: "read-height-then-slot",
    foundBy: "starstream-to-wasm/wit/cardano.wit",
    reason: "Check ordered height then current-slot calls preserve exact i64 maximum (2^63 - 1).",
    actions: [{ name: "context", arguments: [] }],
    replies: [{ Result: { id: 0, value: 17n } }, { Result: { id: 1, value: i64Maximum } }],
  },
  {
    dir: "cases",
    id: "read-height-then-slot-minimum",
    foundBy: "starstream-to-wasm/wit/cardano.wit",
    reason: "Check ordered height then current-slot calls preserve negative 64-bit precision and i64 minimum.",
    actions: [{ name: "context", arguments: [] }],
    replies: [{ Result: { id: 0, value: -9007199254740993n } }, { Result: { id: 1, value: i64Minimum } }],
  },
  {
    dir: "cases",
    id: "read-across-invocations",
    foundBy: "starstream-to-wasm/wit/cardano.wit",
    reason: "Check Cardano request/reply ordering and exact i64 results across three sequential export invocations.",
    actions: [
      { name: "height_value", arguments: [] },
      { name: "context", arguments: [] },
      { name: "height_value", arguments: [] },
    ],
    replies: [
      { Result: { id: 0, value: 31n } },
      { Result: { id: 1, value: -7n } },
      { Result: { id: 2, value: 47n } },
      { Result: { id: 3, value: 9007199254740995n } },
    ],
  },
  {
    dir: "cases",
    id: "retained-retry-after-admission-refusal",
    foundBy: "Cardano context.star admission-refusal retained-retry boundary",
    reason: "Retry height_value with the reply retained after an earlier extra-argument admission refusal.",
    actions: [{ name: "height_value", arguments: [] }],
    replies: [{ Result: { id: 0, value: 17n } }],
  },
  {
    dir: "cases",
    id: "fresh-recovery-read-height",
    foundBy: "Cardano context.star fresh-guest recovery boundary",
    reason: "A fresh invocation after a trapped instance reads block-height and returns 29.",
    actions: [{ name: "height_value", arguments: [] }],
    replies: [{ Result: { id: 0, value: 29n } }],
  },
  {
    dir: "refused",
    id: "current-slot-rejected",
    foundBy: "Cardano context.star and the typed host reply boundary",
    reason: "The ordered context fixture supplies the block height and rejects the subsequent slot read.",
    actions: [{ name: "context", arguments: [] }],
    replies: [
      { Result: { id: 0, value: 17n } },
      { Failed: { id: 1, reason: "no fixture response for current-slot" } },
    ],
  },
  {
    dir: "refused",
    id: "later-height-rejected",
    foundBy: "Cardano context.star and the typed host reply boundary",
    reason: "A later invocation encounters an exhausted response queue on its first host request.",
    actions: [{ name: "height_value", arguments: [] }, { name: "context", arguments: [] }],
    replies: [
      { Result: { id: 0, value: 17n } },
      { Failed: { id: 1, reason: "no fixture response for block-height" } },
    ],
  },
  {
    dir: "refused",
    id: "slot-reply-wrong-type",
    foundBy: "Cardano context.star and the typed host reply boundary",
    reason: "The embedding answers an i64 slot request with a boolean after correctly answering the height request.",
    actions: [{ name: "context", arguments: [] }],
    replies: [
      { Result: { id: 0, value: 17n } },
      { Result: { id: 1, value: true } },
    ],
  },
  {
    dir: "refused",
    id: "admission-refusal-extra-arg",
    foundBy: "Cardano context.star pre-entry admission guard",
    reason: "An extra argument to zero-argument height_value is refused before guest entry, retaining follow-up invocation and reply.",
    actions: [{ name: "height_value", arguments: [0] }, { name: "height_value", arguments: [] }],
    replies: [{ Result: { id: 0, value: 17n } }],
    expectRefused: "invalid-export-arguments",
  },
  {
    dir: "refused",
    id: "trap-retains-followup",
    foundBy: "Cardano context.star host-failure reentry boundary",
    reason: "When context traps on a failed slot reply, the queued follow-up invocation and reply remain unconsumed with empty effect scopes.",
    actions: [{ name: "context", arguments: [] }, { name: "height_value", arguments: [] }],
    replies: [
      { Result: { id: 0, value: 17n } },
      { Failed: { id: 1, reason: "no fixture response for current-slot" } },
      { Result: { id: 2, value: 29n } },
    ],
  },
];

function formatAction({ name, arguments: args }: Action): string {
  return `{ CallExport = { name = ${JSON.stringify(name)}, arguments = [${args.join(", ")}] } }`;
}

function formatReply(reply: Reply): string {
  if ("Failed" in reply) {
    return `{ Failed = { id = ${reply.Failed.id}, reason = ${JSON.stringify(reply.Failed.reason)} } }`;
  }
  return `{ Result = { id = ${reply.Result.id}, value = ${reply.Result.value} } }`;
}

export async function writeCases(regenerateTypedArtifact = true) {
  await mkdir(casesDir, { recursive: true });
  await mkdir(refusedDir, { recursive: true });
  if (regenerateTypedArtifact) {
    const checked = checkedProgram(source, await auditBindings());
    await Bun.write(join(casesDir, "context.typed.json"), JSON.stringify(checked));
  }
  for (const spec of specs) {
    const dataFile = spec.dir === "cases" ? "context.typed.json" : "../cases/context.typed.json";
    const expectBlock = spec.expectRefused
      ? `\n[expect]\nhalt = "stuck"\nclass = "refused"\ncompare = ["outcome", "reason"]\n\n[expect.cells]\noutcome = "refused"\nreason = ${JSON.stringify(spec.expectRefused)}\n`
      : "";
    const content = `[provenance]
found_by = ${JSON.stringify(spec.foundBy)}
reason = ${JSON.stringify(spec.reason)}

[inputs]
PGM = { "$data-file" = ${JSON.stringify(dataFile)} }
ACTIONS = [${spec.actions.map(formatAction).join(", ")}]
HOST_REPLIES = [
  ${spec.replies.map(formatReply).join(",\n  ")},
]
${expectBlock}`;
    await Bun.write(join(import.meta.dir, spec.dir, `${spec.id}.toml`), content);
  }
}

if (import.meta.main) {
  const skipTypecheck = Bun.argv.includes("--cases-only");
  await writeCases(!skipTypecheck);
}
