import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../run";

type Diagnostic = { module: string; code: string; kind: string };
type CheckerDiagnostic =
  | { Body: { module: string; reason: string } }
  | { At: { diagnostic: CheckerDiagnostic } };

const codes = new Map([
  ["type-mismatch", "E0008"],
  ["enum-payload-mismatch", "E0024"],
  ["enum-scrutinee-mismatch", "E0025"],
  ["refutable-let-pattern", "E0057"],
]);

function checkedDiagnostic(value: CheckerDiagnostic): Diagnostic {
  if ("At" in value) return checkedDiagnostic(value.At.diagnostic);
  assert.ok("Body" in value, JSON.stringify(value));
  const { reason, module } = value.Body;
  const code = codes.get(reason);
  assert.ok(code, `Unmapped KRS checker diagnostic ${reason}`);
  return { code, kind: "error", module };
}

function krs(root: string, entry: string): Diagnostic[] {
  const checked = checkGraph(loadModuleGraph(entry, root));
  const diagnostics = (checked.cells.module_diagnostics as CheckerDiagnostic[]).map(checkedDiagnostic);
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    assert.ok(checked.cells.typed_module_graph);
    assert.deepEqual(diagnostics, []);
  } else {
    assert.equal(checked.class, "refused", checked.reason);
    assert.equal(checked.cells.outcome, "rejected");
    assert.ok(diagnostics.length, checked.reason);
  }
  return diagnostics;
}

async function native(root: string, entry: string): Promise<Diagnostic[]> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen 583a module checker");
  const fingerprint = Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).arrayBuffer(), "hex");
  assert.equal(fingerprint, "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754");
  const result = Bun.spawnSync([oracle, entry, root]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] }).diagnostics;
}

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: Pick<WorkspaceFixture, "source" | "entry_path">;
};
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^[a-z-]+\.star$/);
const fixture = await Bun.file(join(import.meta.dir, "fixtures", inputs.entry_path)).bytes();
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(fixture));

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const diagnostics = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, mode === "--native" ? native : krs);
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind])),
}, readings: [] }));
