import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type Diagnostic = { module: string; code: string; kind: string };
type Case = { source: string; sha256: string; diagnostics: Diagnostic[] };

const receipt = await Bun.file(join(import.meta.dir, "NATIVE-RECEIPT.json")).json() as {
  starstream: string;
  oracleSha256: string;
  cases: Case[];
};
const catalog = await Bun.file(join(import.meta.dir, "../wit-packages/combined.json")).json();
assert.equal(receipt.starstream, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: Pick<WorkspaceFixture, "source" | "entry_path">;
};
assert.equal(protocol, "kink-implementation/6");
const fixture = receipt.cases.find(({ source }) => source === inputs.entry_path);
assert.ok(fixture);
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), fixture.sha256);
assert.deepEqual(bytes, Buffer.from(await Bun.file(join(import.meta.dir, "fixtures", fixture.source)).bytes()));

const mode = Bun.argv[2];
assert.ok(mode === "native" || mode === "krs");
const diagnostics = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, async (root, entry): Promise<Diagnostic[]> => {
  if (mode === "native") {
    const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
    assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen module checker");
    const hash = Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex");
    assert.equal(hash, receipt.oracleSha256);
    const result = Bun.spawnSync([oracle, entry, root]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    return (JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] }).diagnostics;
  }

  const checked = checkGraph(loadModuleGraph(entry, root), catalog);
  const diagnostics = checked.cells.module_diagnostics as { Body: { module: string; reason: string } }[];
  if (checked.class === "finished") {
    assert.ok(checked.cells.typed_module_graph);
    assert.deepEqual(diagnostics, []);
    return [];
  }

  assert.equal(checked.class, "refused", checked.reason);
  assert.equal(checked.cells.outcome, "rejected", checked.reason);
  assert.ok(diagnostics.length, checked.reason);
  return diagnostics.map(({ Body }) => {
    assert.equal(Body.reason, "refutable-let-pattern");
    return { module: Body.module, code: "E0057", kind: "error" };
  });
});

assert.deepEqual(diagnostics, fixture.diagnostics);
const diagnostic = JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind]));
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
