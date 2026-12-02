import { ok, strictEqual } from "node:assert";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { observeNativeCheck } from "../../../native-diagnostic";
import { checkGraph } from "../../../../run";
import { loadModuleGraph } from "../../../../../syntax/module-graph";

const codes = new Map([
  ["unsigned-negation", "E0005"],
  ["match-arm-type-mismatch", "E0008"],
  ["return-mismatch", "E0009"],
  ["non-exhaustive-match", "E0027"],
  ["unreachable-pattern", "E0028"],
  ["literal-out-of-range", "E0044"],
  ["is-check-requires-utxo", "E0046"],
  ["linear-abi-method-use", "E0049"],
]);

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string };
};
strictEqual(protocol, "kink-implementation/6");
const { entry_path: entry } = inputs;
ok(/^[a-z][a-z-]+\.star$/.test(entry), "Expected a single Starstream source file");
const source = Buffer.from(inputs.source.$hex, "hex").toString("utf8");
if (entry === "exact.star") {
  const originals = Bun.TOML.parse(await Bun.file(new URL("../../FLOW.toml", import.meta.url)).text()) as {
    program: { id: string; text?: string }[];
  };
  strictEqual(source, originals.program.find(({ id }) => id === "typecheck::tests::non_exhaustive_match_error")?.text);
}

function nativeCode() {
  const result = observeNativeCheck(source, entry);
  if (result.end === "final") return "accepted";
  strictEqual(result.end, "rejected");
  const code = /^type:entry:(E[0-9]{4})$/.exec(result.refused?.reason ?? "")?.[1];
  ok(code, "Expected one native type diagnostic");
  return code;
}

type CheckedWidthMatch = { MatchVariants: { arms: { Case: {
  body: { Tail: { value: { Integer: { ty: string; value: number } } } };
} }[] } };

type CheckedWidthModule = {
  program: { Definitions: { definitions: { Helper?: {
    name: string;
    body: { Assign: { next: CheckedWidthMatch } };
  } }[] } };
};

function checkContextualWidth(graph: unknown) {
  const { Modules: { modules: [module] } } = graph as {
    Modules: { modules: ({ Module: CheckedWidthModule } | { Linked: CheckedWidthModule })[] };
  };
  const { program } = "Linked" in module ? module.Linked : module.Module;
  const helper = program.Definitions.definitions.find(({ Helper }) => Helper?.name === "test")?.Helper;
  const literal = helper?.body.Assign.next.MatchVariants.arms[0]?.Case.body.Tail.value.Integer;
  strictEqual(literal?.ty, "U8");
  strictEqual(literal?.value, 255);
}

async function krsCode() {
  const directory = await mkdtemp(join(tmpdir(), "starstream-enum-match-order-"));
  try {
    const file = join(directory, entry);
    await Bun.write(file, source);
    const result = checkGraph(loadModuleGraph(file));
    if (result.class === "finished") {
      ok(result.cells.typed_module_graph, "Expected a checked graph");
      if (entry === "contextual-width.star") {
        checkContextualWidth(result.cells.typed_module_graph);
      }
      return "accepted";
    }
    strictEqual(result.class, "refused");
    const code = codes.get(result.reason ?? "");
    ok(code, `Unexpected KRS refusal: ${result.reason}`);
    return code;
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

const diagnostic = Bun.argv[2] === "--native" ? nativeCode() : await krsCode();
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
