import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type Diagnostic = { module: string; code: string; kind: string };
type CheckedDiagnostic =
  | { Body: { module: string; reason: string } }
  | { At: { diagnostic: CheckedDiagnostic } };
type Case = { source: string; sourceSha256: string; diagnostics: Diagnostic[] };

const mode = Bun.argv[2];
assert.ok(["--krs", "--native", "--krs-defect", "--native-defect"].includes(mode));
const defect = mode.endsWith("-defect");
const directory = defect ? join(import.meta.dir, "native-defects") : import.meta.dir;
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: Pick<WorkspaceFixture, "entry_path" | "source">;
};
assert.equal(protocol, "kink-implementation/6");

const receipt = await Bun.file(join(directory, "NATIVE-RECEIPT.json")).json() as {
  pin: string; oracleSha256: string; cases: Case[];
};
assert.equal(receipt.pin, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");
const fixture = receipt.cases.find(({ source }) => source === inputs.entry_path);
assert.ok(fixture, "Register this source with the frozen native checker");
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), fixture.sourceSha256);
assert.deepEqual(bytes, Buffer.from(await Bun.file(join(directory, "fixtures", fixture.source)).bytes()));

const codes = new Map([
  ["enum-scrutinee-mismatch", "E0025"],
  ["refutable-let-pattern", "E0057"],
]);
function mapDiagnostic(value: CheckedDiagnostic): Diagnostic {
  if ("At" in value) return mapDiagnostic(value.At.diagnostic);
  const { module, reason } = value.Body;
  const code = codes.get(reason);
  assert.ok(code, `Unmapped KRS checker diagnostic ${reason}`);
  return { module, code, kind: "error" };
}

const observation = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, async (root, entry) => {
  if (mode.startsWith("--native")) {
    const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
    assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen module checker");
    assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"), receipt.oracleSha256);
    const run = Bun.spawnSync([oracle, entry, root]);
    assert.equal(run.exitCode, 0, run.stderr.toString());
    const { diagnostics } = JSON.parse(run.stdout.toString()) as { diagnostics: Diagnostic[] };
    assert.deepEqual(diagnostics, fixture.diagnostics);
    if (defect) {
      assert.deepEqual(diagnostics, [{ kind: "error", module: fixture.source, code: "E0008" }]);
      return { end: "rejected", message: diagnostics[0].code, readings: [] };
    }
    return end(diagnostics);
  }

  const checked = checkGraph(loadModuleGraph(entry, root));
  const diagnostics = (checked.cells.module_diagnostics as CheckedDiagnostic[]).map(mapDiagnostic);
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    assert.ok(checked.cells.typed_module_graph);
    assert.deepEqual(diagnostics, []);
  } else {
    assert.ok(!defect, checked.reason);
    assert.equal(checked.class, "refused", checked.reason);
    assert.equal(checked.cells.outcome, "rejected", checked.reason);
    assert.ok(diagnostics.length, checked.reason);
  }
  return end(diagnostics);
});

function end(diagnostics: Diagnostic[]) {
  const diagnostic = diagnostics.length ? JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind])) : "";
  return { end: "final", cells: { diagnostic }, readings: [] };
}
console.log(JSON.stringify(observation));
