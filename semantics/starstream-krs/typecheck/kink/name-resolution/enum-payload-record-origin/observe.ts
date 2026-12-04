import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type Diagnostic = { module: string; code: string; kind: string };
type Case = { source: string; sourceSha256: string; native: Diagnostic[] };
const scope = Bun.argv[3];
assert.ok(scope === undefined || scope === "nested-option" || scope === "projected-tuple" || scope === "record-tuple");
const directory = scope === undefined ? import.meta.dir : join(import.meta.dir, scope);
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
assert.ok(fixture);
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), fixture.sourceSha256);
assert.deepEqual(bytes, Buffer.from(await Bun.file(join(directory, "fixtures", fixture.source)).bytes()));

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const cells = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, async (root, entry) => {
  if (mode === "--native") {
    const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
    assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen 583a module checker");
    assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"), receipt.oracleSha256);
    const compiled = Bun.spawnSync([oracle, entry, root]);
    assert.equal(compiled.exitCode, 0, compiled.stderr.toString());
    const { diagnostics } = JSON.parse(compiled.stdout.toString()) as { diagnostics: Diagnostic[] };
    assert.deepEqual(diagnostics, fixture.native);
    return { diagnostic: JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind])) };
  }

  const checked = checkGraph(loadModuleGraph(entry, root));
  const diagnostics = checked.cells.module_diagnostics as { Body: { module: string; reason: string } }[];
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    assert.deepEqual(diagnostics, []);
    assert.ok(checked.cells.typed_module_graph);
  } else {
    assert.equal(checked.class, "refused", checked.reason);
    assert.equal(checked.cells.outcome, "rejected", checked.reason);
    assert.ok(diagnostics.length, checked.reason);
  }
  const codes = new Map([
    ["return-mismatch", "E0009"],
    ["type-mismatch", "E0008"],
    ["pattern-literal-type-mismatch", "E0008"],
    ["unknown-record-field", "E0018"],
    ["enum-payload-mismatch", "E0024"],
    ["enum-scrutinee-mismatch", "E0025"],
    ["non-exhaustive-match", "E0027"],
    ["unreachable-pattern", "E0028"],
    ["tuple-pattern-shape", "E0056"],
  ]);
  return {
    diagnostic: JSON.stringify(diagnostics.map(({ Body }) => {
      const code = codes.get(Body.reason);
      assert.ok(code, `Unclassified KRS diagnostic ${Body.reason}`);
      return [Body.module, code, "error"];
    })),
  };
});
console.log(JSON.stringify({ end: "final", cells, readings: [] }));
