import assert from "node:assert/strict";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../run";
import { fixture, type Diagnostic } from "./fixture";

type CheckedDiagnostic =
  | { Body: { module: string; reason: string } }
  | { At: { diagnostic: CheckedDiagnostic } };

const codeForReason = new Map([
  ["unbound-name", "E0001"],
  ["assignment-mismatch", "E0003"],
  ["type-mismatch", "E0008"],
  ["pattern-literal-type-mismatch", "E0008"],
  ["unknown-record-constructor", "E0016"],
  ["unknown-namespace", "E0017"],
  ["unknown-record-field", "E0018"],
  ["duplicate-record-field", "E0019"],
  ["missing-record-field", "E0020"],
  ["enum-scrutinee-mismatch", "E0025"],
  ["call-argument-type", "E0031"],
  ["refutable-let-pattern", "E0057"],
  ["enum-payload-mismatch", "E0024"],
  ["let-else-fallthrough", "E0058"],
  ["branch-type-mismatch", "E0008"],
  ["tuple-pattern-shape", "E0056"],
]);

function mapDiagnostic(value: CheckedDiagnostic): Diagnostic {
  if ("At" in value) return mapDiagnostic(value.At.diagnostic);
  assert.ok("Body" in value, JSON.stringify(value));
  const { module, reason } = value.Body;
  const code = codeForReason.get(reason);
  assert.ok(code, `Unmapped KRS checker diagnostic ${reason}`);
  return { module, code, kind: "error" };
}

const { workspace, expected, receipt } = await fixture();
const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");

const diagnostics = await withWorkspaceFixture(workspace, async (root, entry) => {
  if (mode === "--native") {
    const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
    assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen 583a module checker");
    assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"), receipt.checkerSha256);
    const result = Bun.spawnSync([oracle, entry, root]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    const { diagnostics } = JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] };
    assert.deepEqual(diagnostics, expected.diagnostics);
    return diagnostics;
  }

  const checked = checkGraph(loadModuleGraph(entry, root));
  const diagnostics = (checked.cells.module_diagnostics as CheckedDiagnostic[]).map(mapDiagnostic);
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    assert.ok(checked.cells.typed_module_graph);
    assert.deepEqual(diagnostics, []);
  } else {
    assert.equal(checked.class, "refused", checked.reason);
    assert.equal(checked.cells.outcome, "rejected", checked.reason);
    assert.ok(diagnostics.length, checked.reason);
  }
  return diagnostics;
});

console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind])),
}, readings: [] }));
