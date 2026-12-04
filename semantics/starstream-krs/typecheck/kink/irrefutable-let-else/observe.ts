import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { loadFixtureGraph, withWorkspaceFixture, type WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../run";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: Pick<WorkspaceFixture, "source" | "entry_path">;
};
assert.equal(protocol, "kink-implementation/6");
const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const source = await Bun.file(join(import.meta.dir, "fixtures", inputs.entry_path)).bytes();
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(source));

const fixture: WorkspaceFixture = { ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] };
const codes: Readonly<Record<string, string>> = {
  "unbound-name": "E0001",
  "duplicate-local": "E0002",
  "return-mismatch": "E0009",
  "missing-return": "E0010",
  "let-else-fallthrough": "E0058",
};
const equivalents = new Map([
  ["record-fallback.star", "annotated-record-plain.star"],
  ["tuple-fallback.star", "tuple-plain.star"],
]);

function program(result: ReturnType<typeof checkGraph>): unknown {
  assert.equal(result.class, "finished", result.reason);
  assert.equal(result.cells.outcome, "completed");
  const graph = result.cells.typed_module_graph as {
    Modules: { modules: { Module: { program: unknown } }[] };
  };
  assert.equal(graph.Modules.modules.length, 1);
  return graph.Modules.modules[0].Module.program;
}

function nativeDiagnostics(root: string, entry: string) {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen source checker");
  const result = Bun.spawnSync([oracle, entry, root]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const { diagnostics } = JSON.parse(result.stdout.toString()) as {
    diagnostics: { module: string; code: string }[];
  };
  return diagnostics.map(({ module, code }) => [module, code]);
}

async function checkedDiagnostics() {
  const result = checkGraph(await loadFixtureGraph(fixture));
  if (result.class === "finished") {
    const checked = program(result);
    const reference = equivalents.get(inputs.entry_path);
    if (reference) {
      const ordinary = checkGraph(loadModuleGraph(join(import.meta.dir, "fixtures", reference)));
      assert.deepEqual(checked, program(ordinary));
    }
    return [];
  }

  assert.equal(result.class, "refused");
  const code = codes[result.reason ?? ""];
  assert.ok(code, result.reason);
  return [[inputs.entry_path, code]];
}

const diagnostics = mode === "--native"
  ? await withWorkspaceFixture(fixture, nativeDiagnostics)
  : await checkedDiagnostics();
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(diagnostics) }, readings: [] }));
