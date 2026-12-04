import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../run";

type Diagnostic = { module: string; code: string; kind: string };
type SignatureDiagnostic = { Signature: { module: string; name: string; reason: string } };

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: Pick<WorkspaceFixture, "entry_path" | "source">;
};
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^(compact|spaced|filled)\.star$/);
const fixture = await Bun.file(join(import.meta.dir, "fixtures", inputs.entry_path)).bytes();
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(fixture));

function krs(root: string, entry: string): Diagnostic[] {
  const checked = checkGraph(loadModuleGraph(entry, root));
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    assert.ok(checked.cells.typed_module_graph);
    assert.deepEqual(checked.cells.module_diagnostics, []);
    return [];
  }
  assert.equal(checked.class, "refused", checked.reason);
  assert.equal(checked.cells.outcome, "rejected");
  const diagnostics = checked.cells.module_diagnostics as SignatureDiagnostic[];
  assert.ok(diagnostics.length, `No checked diagnostics for ${checked.reason}`);
  assert.deepEqual(checked.cells.module_diagnostic, diagnostics[0]);
  assert.equal(checked.cells.reason, "generic-arity");
  return diagnostics.map(diagnostic => {
    assert.ok("Signature" in diagnostic, "Expected a signature diagnostic");
    const { module, name, reason } = diagnostic.Signature;
    assert.equal(name, "f");
    assert.equal(reason, "generic-arity");
    return { module, code: "E0042", kind: "error" };
  });
}

async function native(root: string, entry: string): Promise<Diagnostic[]> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen 583a module checker");
  const sha = new Bun.CryptoHasher("sha256").update(await Bun.file(oracle).arrayBuffer()).digest("hex");
  assert.equal(sha, "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754");
  const result = Bun.spawnSync([oracle, entry, root]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] }).diagnostics;
}

const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");
const diagnostics = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, mode === "--native" ? native : krs);
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind])),
}, readings: [] }));
