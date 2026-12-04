import assert from "node:assert/strict";
import { basename, join, resolve } from "node:path";
import { nativeDeclarationOrigins, typedDeclarationObserver } from "./origins";

const repository = resolve(import.meta.dir, "../../../../../..");
const provenance = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "PROVENANCE.toml")).text()) as {
  starstream: string; native_wrapper: { suite: string; source_sha256: string; log_sha256: string };
};
const hash = (bytes: Uint8Array) => Bun.CryptoHasher.hash("sha256", bytes, "hex");

function pinnedFile(path: string) {
  const git = Bun.spawnSync(["git", "-C", repository, "show", `${provenance.starstream}:${path}`]);
  assert.equal(git.exitCode, 0, git.stderr.toString());
  return git.stdout;
}

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry_path: string; source: { $hex: string }; needs_sha256lib?: boolean };
};
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^inputs\/[a-z0-9_]+\.star$/);
const isHash = inputs.entry_path === "inputs/require_hash_preimage.star";
assert.equal(inputs.needs_sha256lib ?? false, isHash);
const wrapped = `starstream-to-wasm/tests/${inputs.entry_path}`;
if (isHash) assert.equal(pinnedFile(wrapped).toString(), "../../../examples/require_hash_preimage.star");
const source = pinnedFile(isHash ? "examples/require_hash_preimage.star" : wrapped);
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), source);

async function native() {
  const baseline = Bun.TOML.parse(await Bun.file(join(repository, "semantics/starstream-krs/docs/native-baseline.toml")).text()) as {
    completion_target_snapshot_wrappers: {
      starstream: string; suite: string; wrapper_sha256: string; log_sha256: string;
      environment: { INSTA_UPDATE: string }; passed: string[];
    };
  };
  const receipt = baseline.completion_target_snapshot_wrappers;
  assert.equal(receipt.starstream, provenance.starstream);
  assert.equal(receipt.suite, provenance.native_wrapper.suite);
  assert.equal(receipt.wrapper_sha256, provenance.native_wrapper.source_sha256);
  assert.equal(hash(pinnedFile("starstream-to-wasm/tests/snapshots.rs")), receipt.wrapper_sha256);
  assert.equal(receipt.log_sha256, provenance.native_wrapper.log_sha256);
  assert.equal(receipt.environment.INSTA_UPDATE, "no");
  assert.ok(receipt.passed.includes("inputs"));
  const snapshotPath = `starstream-to-wasm/tests/snapshots/inputs@${basename(inputs.entry_path)}.snap`;
  const snapshot = pinnedFile(snapshotPath);
  const sections = snapshot.toString().split("==== AST ====\n");
  assert.equal(sections.length, 2, snapshotPath);
  return nativeDeclarationOrigins(sections[1]!.split("\n==== ")[0]!, source);
}

const [, , mode] = Bun.argv;
assert.ok(mode === "--native" || mode === "--krs");
const declarations = mode === "--native" ? await native()
  : (await typedDeclarationObserver())(source, inputs.entry_path);
const observation = { source_sha256: hash(source), declarations };
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
