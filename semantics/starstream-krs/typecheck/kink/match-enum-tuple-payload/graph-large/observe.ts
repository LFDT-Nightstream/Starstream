import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: Pick<WorkspaceFixture, "source" | "entry_path">;
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, "integer-all-byte-values.star");
const source = Buffer.from(inputs.source.$hex, "hex");
const pin = await Bun.file(join(import.meta.dir, "../standalone-large/native-e0027.json")).json() as {
  starstream: string;
  source_sha256: string;
  oracle_sha256: string;
};
assert.equal(pin.starstream, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");
assert.equal(Bun.CryptoHasher.hash("sha256", source, "hex"), pin.source_sha256);

type Diagnostic = { module: string; code: string; kind: string };

function checkKrs(root: string, entry: string): Diagnostic[] {
  const checked = checkGraph(loadModuleGraph(entry, root));
  assert.equal(checked.class, "refused", checked.reason);
  assert.equal(checked.cells.outcome, "rejected");
  assert.equal(checked.reason, "non-exhaustive-match");
  const diagnostics = checked.cells.module_diagnostics as { Body: { module: string; reason: string } }[];
  assert.equal(diagnostics.length, 1);
  return diagnostics.map(({ Body }) => {
    assert.equal(Body.reason, "non-exhaustive-match");
    return { module: Body.module, code: "E0027", kind: "error" };
  });
}

async function checkNative(root: string, entry: string): Promise<Diagnostic[]> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen 583a module checker");
  assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"), pin.oracle_sha256);
  const result = Bun.spawnSync([oracle, entry, root]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] }).diagnostics;
}

const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");
const diagnostics = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, mode === "--native" ? checkNative : checkKrs);
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind])),
}, readings: [] }));
