import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../run";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: Pick<WorkspaceFixture, "source" | "entry_path">;
};
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^[a-z-]+\.star$/);
const fixtures = join(import.meta.dir, "fixtures");
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(await Bun.file(join(fixtures, inputs.entry_path)).bytes()));

type Diagnostic = { module: string; code: string; kind: string };
const codes = new Map([
  ["type-mismatch", "E0008"],
  ["unknown-record-field", "E0018"],
  ["duplicate-record-field", "E0019"],
  ["missing-record-field", "E0020"],
  ["refutable-let-pattern", "E0057"],
]);

function checkedProgram(end: ReturnType<typeof checkGraph>) {
  assert.equal(end.class, "finished", end.reason);
  assert.equal(end.cells.outcome, "completed");
  const graph = end.cells.typed_module_graph as { Modules: { modules: { Module: { program: unknown } }[] } };
  assert.equal(graph.Modules.modules.length, 1);
  return graph.Modules.modules[0]!.Module.program;
}

function krs(root: string, entry: string): Diagnostic[] {
  const checked = checkGraph(loadModuleGraph(entry, root));
  if (checked.class === "finished") {
    const program = checkedProgram(checked);
    if (inputs.entry_path === "plain-record.star") {
      const annotated = checkGraph(loadModuleGraph(join(fixtures, "annotated-record.star")));
      assert.deepEqual(program, checkedProgram(annotated),
        "The inferred record must use the same checked projections as its annotated control");
    }
    return [];
  }
  assert.equal(checked.class, "refused", checked.reason);
  const code = codes.get(checked.reason ?? "");
  assert.ok(code, `Unexpected KRS diagnostic ${checked.reason}`);
  return [{ code, kind: "error", module: inputs.entry_path }];
}

async function native(root: string, entry: string): Promise<Diagnostic[]> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen 583a module checker");
  const sha = new Bun.CryptoHasher("sha256").update(await Bun.file(oracle).arrayBuffer()).digest("hex");
  assert.equal(sha, "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754",
    "Expected the module checker attested by the frozen native census");
  const result = Bun.spawnSync([oracle, entry, root]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] }).diagnostics;
}

const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");
const observed = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, mode === "--native" ? native : krs);
const diagnostics = observed.map(({ code, kind, module }) => [module, code, kind]);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(diagnostics) }, readings: [] }));
