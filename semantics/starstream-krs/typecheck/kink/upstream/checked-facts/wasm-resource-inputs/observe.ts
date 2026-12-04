import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { canonicalJson, checkedResourceFacts } from "../observe";

const model = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../../.."));
const repository = resolve(model, "../..");
const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const selections = new Map<string, string[]>([
  ["utxo_public.star", ["Counter"]],
  ["utxo_types.star", ["MyUtxo", "script_accepts_utxos"]],
  ["token_mint.star", ["MyToken"]],
  ["token_mint_burn.star", ["MyToken", "call_token_mint"]],
  ["token_attach.star", ["MyToken", "Holder", "attach_any", "move_token"]],
]);

type Request = {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string; test_suite: string; test_name: string };
};
const { protocol, inputs }: Request = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.test_suite, "starstream-to-wasm/snapshots");
assert.equal(inputs.test_name, "inputs");
const selection = selections.get(inputs.entry_path);
assert.ok(selection, "Expected an original UTXO or token fixture");
const source = Bun.spawnSync(["git", "-C", repository, "show",
  `${revision}:starstream-to-wasm/tests/inputs/${inputs.entry_path}`]);
assert.equal(source.exitCode, 0, source.stderr.toString());
assert.deepEqual(source.stdout, Buffer.from(inputs.source.$hex, "hex"));

const directory = await mkdtemp(join(tmpdir(), "starstream-original-resource-facts-"));
try {
  const entry = join(directory, inputs.entry_path);
  await Bun.write(entry, source.stdout);
  let facts: unknown;
  if (Bun.argv.includes("--native")) {
    const oracle = Bun.env.STARSTREAM_CHECKED_RESOURCE_ORACLE ?? join(import.meta.dir, ".native-oracle");
    const native = Bun.spawnSync([oracle, "--resources", entry, ...selection]);
    assert.equal(native.exitCode, 0, native.stderr.toString());
    facts = JSON.parse(native.stdout.toString());
  } else {
    const [{ loadModuleGraph }, { checkGraph }] = await Promise.all([
      import(join(model, "syntax/module-graph.ts")),
      import(join(model, "typecheck/run.ts")),
    ]);
    const checked = checkGraph(loadModuleGraph(entry, directory));
    assert.equal(checked.class, "finished");
    assert.equal(checked.cells.outcome, "completed");
    assert.deepEqual(checked.cells.module_diagnostics, []);
    facts = checkedResourceFacts(checked.cells.typed_module_graph, inputs.entry_path, selection);
  }
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJson(facts) }, readings: [] }));
} finally {
  await rm(directory, { recursive: true, force: true });
}
