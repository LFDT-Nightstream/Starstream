import assert from "node:assert/strict";
import { basename, join, resolve } from "node:path";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { canonicalJson, checkedWholeBodyFacts } from "../observe";
import { checkedSnapshotCatalog, pinnedSnapshotFile } from "../snapshot-inputs";

type Inputs = Pick<WorkspaceFixture, "source" | "entry_path"> & {
  test_suite: string;
  test_name: string;
};

const model = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../../.."));
const repository = resolve(model, "../..");
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.test_suite, "starstream-to-wasm/snapshots");
assert.equal(inputs.test_name, "inputs");
const { entry_path: name, source } = inputs;
assert.equal(basename(name), name);
assert.deepEqual(Buffer.from(source.$hex, "hex"),
  pinnedSnapshotFile(repository, `starstream-to-wasm/tests/inputs/${name}`));

const facts = await withWorkspaceFixture({
  entry_path: name, source, fixture_paths: [], fixture_sources: [], workspace: false,
}, async (directory, entry) => {
  if (Bun.argv.includes("--native")) {
    const oracle = Bun.env.STARSTREAM_CHECKED_WHOLE_SOURCE_ORACLE ?? join(import.meta.dir, ".native-oracle");
    const result = Bun.spawnSync([oracle, "--whole", directory, entry]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    return JSON.parse(result.stdout.toString());
  }
  const [{ loadModuleGraph }, { checkGraph }] = await Promise.all([
    import(join(model, "syntax/module-graph.ts")),
    import(join(model, "typecheck/run.ts")),
  ]);
  const result = checkGraph(loadModuleGraph(entry, directory), await checkedSnapshotCatalog(name, model, repository));
  assert.equal(result.class, "finished");
  assert.equal(result.cells.outcome, "completed");
  assert.deepEqual(result.cells.module_diagnostics, []);
  return checkedWholeBodyFacts(result.cells.typed_module_graph, name);
});
assert.equal(facts.module, name);
assert.ok(Array.isArray(facts.definitions));
assert.ok(Array.isArray(facts.imports));
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJson(facts) }, readings: [] }));
