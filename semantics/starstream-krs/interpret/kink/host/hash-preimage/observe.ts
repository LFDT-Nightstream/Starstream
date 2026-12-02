import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { interpretProgram } from "../../../run";
import { wasmPath } from "../compiled-wasm/fixture";
import { bytes, cases, entry, nativeSource } from "./fixture";

type Output = { dropped: boolean; methods: string[][] };
type Capabilities = "End" | { Method: { name: string; rest: Capabilities } };
type Resource = { Live: { methods: Capabilities } } | { Retired: unknown };
type GuestOutcome = { Returned: { ty: string; resources: Record<string, Resource> } } | { Trapped: { kind: string } };
type Invocation = { RunTest: { module: string; index: number } };

const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { program: unknown; entry: string; invocations: Invocation[]; replies: unknown[] };
};
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
const [action] = inputs.invocations;
const fixture = cases[action?.RunTest?.index];
if (inputs.entry !== entry || inputs.invocations.length !== 1 || action?.RunTest?.module !== entry || !fixture) {
  throw new Error("Expected one original hash-preimage test selector");
}

function returned(events: unknown[], outputs: Output[]) {
  return { outcome: "completed", reason: "", observations: [
    JSON.stringify(events),
    ...outputs.map(({ dropped, methods }) => JSON.stringify({ dropped, methods: methods.map((words) => words.join(",")).sort() })),
  ] };
}

function trapped(kind: string) {
  return { outcome: "trap", reason: kind, observations: [] };
}

function output(resource: Resource): Output {
  if ("Retired" in resource) return { dropped: true, methods: [] };
  const methods: string[][] = [];
  for (let capabilities = resource.Live.methods; capabilities !== "End"; capabilities = capabilities.Method.rest) {
    const digest = Buffer.from(new Bun.CryptoHasher("sha256").update(capabilities.Method.name).digest());
    methods.push([0, 8, 16, 24].map((offset) => digest.readBigUInt64LE(offset).toString()));
  }
  return { dropped: false, methods };
}

async function native() {
  const request = {
    protocol, inputs: {
      source: await bytes(nativeSource), entry_path: entry, test_name: fixture.description,
      needs_sha256lib: true, scalar_events: true, utxo_outputs: true,
    },
  };
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const process = Bun.spawnSync([oracle, "--embedded-test"], {
    env: { ...Bun.env, STARSTREAM_UPSTREAM_SHA256LIB: wasmPath },
    stdin: Buffer.from(JSON.stringify(request)), stdout: "pipe", stderr: "pipe",
  });
  if (process.exitCode !== 0) throw new Error(process.stderr.toString().trim());
  const { end, cells } = parseExactJson(process.stdout.toString()) as {
    end: string;
    cells?: { outcome: string; error?: string; scalar_events?: unknown[]; utxo_outputs?: Output[] };
  };
  if (end === "final" && cells?.outcome === "returned" && cells.scalar_events && cells.utxo_outputs) {
    return returned(cells.scalar_events, cells.utxo_outputs);
  }
  if (end === "final" && cells?.outcome === "trap" && cells.error === "wasm `unreachable` instruction executed") {
    return trapped("explicit-error");
  }
  throw new Error(`Unexpected native outcome for ${fixture.description}: ${JSON.stringify(cells)}`);
}

function krs() {
  const end = interpretProgram(inputs.program, inputs.invocations, entry, inputs.replies);
  const outcome = end.cells.guest_outcome as GuestOutcome;
  if (end.cells.outcome === "trap" && "Trapped" in outcome) return trapped(outcome.Trapped.kind);
  if (end.cells.outcome !== "completed" || !("Returned" in outcome) || outcome.Returned.ty !== "Unit") {
    throw new Error(`Unexpected KRS outcome for ${fixture.description}: ${JSON.stringify(outcome)}`);
  }
  const { trace } = end.cells.guest as { trace: { application_events: unknown[] } };
  return returned(trace.application_events, Object.values(outcome.Returned.resources).map(output));
}

const mode = Bun.argv[2];
if (mode !== "--native" && mode !== "--krs") throw new Error("Select a hash-preimage observation provider");
const cells = mode === "--native" ? await native() : krs();
console.log(JSON.stringify({ end: "final", cells, readings: [] }));
