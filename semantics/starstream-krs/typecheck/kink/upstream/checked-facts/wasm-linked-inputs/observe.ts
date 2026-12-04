import assert from "node:assert/strict";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { basename, dirname, join, resolve } from "node:path";
import { canonicalJson, checkedLinkedFacts } from "../observe";
import { checkedSnapshotCatalog, pinnedSnapshotFile } from "../snapshot-inputs";

const model = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../../.."));
const repository = resolve(model, "../..");
const wasmDependency = "target/wasm32-unknown-unknown/release/sha256lib.wasm";
const wasmDigest = "cd63cad4c4b9ac883656b7a6c24c152c82224c475cb7201ffcef696a71934889";
const selections = new Map<string, string[]>([
  ["blockheight.star", ["reexport", "second"]],
  ["if_abi.star", ["maybe_hello"]],
  ["import_public_key.star", ["foo"]],
  ["inputs/require_hash_preimage.star", ["RequireHashPreimage", "create_hash", "consume_hash"]],
  ["score.star", ["ScoreProgress", "example"]],
]);

type Request = {
  protocol: string;
  inputs: {
    source: { $hex: string }; entry_path: string; test_suite: string; test_name: string; needs_sha256lib?: boolean;
  };
};
const { protocol, inputs }: Request = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.test_suite, "starstream-to-wasm/snapshots");
assert.equal(inputs.test_name, "inputs");
const selection = selections.get(inputs.entry_path);
assert.ok(selection, "Expected an original checked Wasm snapshot fixture");
const needsWasm = inputs.entry_path === "inputs/require_hash_preimage.star";
assert.equal(Boolean(inputs.needs_sha256lib), needsWasm);
const sourcePath = `starstream-to-wasm/tests/inputs/${basename(inputs.entry_path)}`;
let source = pinnedSnapshotFile(repository, sourcePath);
if (needsWasm) {
  assert.equal(Buffer.from(source).toString(), "../../../examples/require_hash_preimage.star");
  source = pinnedSnapshotFile(repository, "examples/require_hash_preimage.star");
}
assert.deepEqual(source, Buffer.from(inputs.source.$hex, "hex"));

const directory = await mkdtemp(join(tmpdir(), "starstream-original-linked-facts-"));
try {
  const entry = join(directory, inputs.entry_path);
  await mkdir(dirname(entry), { recursive: true });
  await Bun.write(entry, source);
  if (needsWasm) {
    const dependency = await Bun.file(Bun.env.STARSTREAM_UPSTREAM_SHA256LIB ?? join(repository, wasmDependency)).bytes();
    assert.equal(new Bun.CryptoHasher("sha256").update(dependency).digest("hex"), wasmDigest);
    const destination = join(directory, wasmDependency);
    await mkdir(dirname(destination), { recursive: true });
    await Bun.write(destination, dependency);
  }
  let facts: unknown;
  if (Bun.argv.includes("--native")) {
    const oracle = Bun.env.STARSTREAM_CHECKED_LINKED_ORACLE ?? join(import.meta.dir, ".native-oracle");
    const native = Bun.spawnSync([oracle, "--linked", directory, entry, ...selection]);
    assert.equal(native.exitCode, 0, native.stderr.toString());
    facts = JSON.parse(native.stdout.toString());
  } else {
    const [{ loadModuleGraph }, { checkGraph }] = await Promise.all([
      import(join(model, "syntax/module-graph.ts")),
      import(join(model, "typecheck/run.ts")),
    ]);
    const checked = checkGraph(loadModuleGraph(entry, directory), await checkedSnapshotCatalog(inputs.entry_path, model, repository));
    assert.equal(checked.class, "finished");
    assert.equal(checked.cells.outcome, "completed");
    assert.deepEqual(checked.cells.module_diagnostics, []);
    facts = checkedLinkedFacts(checked.cells.typed_module_graph, inputs.entry_path, selection);
  }
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJson(facts) }, readings: [] }));
} finally {
  await rm(directory, { recursive: true, force: true });
}
