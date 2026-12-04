import assert from "node:assert/strict";
import { join, resolve } from "node:path";
import { nativePatternOrigins } from "./native-snapshot";
import { typedPatternObserver } from "./typed-origins";

const repository = resolve(import.meta.dir, "../../../../../..");
type FrozenWrapper = { starstream: string; suite: string; wrapper_sha256: string;
  log_sha256: string; environment: { INSTA_UPDATE: string }; passed: string[] };
type Original = { id: string; source: string; source_sha256: string;
  snapshot: string; snapshot_sha256: string };
const provenance = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "PROVENANCE.toml")).text()) as {
  starstream: string; native_wrapper: { suite: string; source_sha256: string; log_sha256: string }; original: Original[];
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
assert.equal(provenance.original.length, 40);
const fixture = provenance.original.find(({ id }) => id === inputs.entry_path);
assert.ok(fixture, inputs.entry_path);
const isHash = fixture.id === "inputs/require_hash_preimage.star";
assert.equal(inputs.needs_sha256lib ?? false, isHash);
if (isHash) {
  assert.equal(fixture.source, "examples/require_hash_preimage.star");
  assert.equal(pinnedFile(`starstream-to-wasm/tests/${fixture.id}`).toString(), "../../../examples/require_hash_preimage.star");
} else {
  assert.equal(fixture.source, `starstream-to-wasm/tests/${fixture.id}`);
}
const source = pinnedFile(fixture.source);
assert.equal(hash(source), fixture.source_sha256, fixture.source);
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), source);

async function native() {
  const baseline = Bun.TOML.parse(await Bun.file(join(repository, "semantics/starstream-krs/docs/native-baseline.toml")).text()) as {
    completion_target_snapshot_wrappers: FrozenWrapper;
  };
  const receipt = baseline.completion_target_snapshot_wrappers;
  assert.equal(receipt.starstream, provenance.starstream);
  assert.equal(receipt.suite, provenance.native_wrapper.suite);
  assert.equal(receipt.wrapper_sha256, provenance.native_wrapper.source_sha256);
  assert.equal(hash(pinnedFile("starstream-to-wasm/tests/snapshots.rs")), receipt.wrapper_sha256);
  assert.equal(receipt.log_sha256, provenance.native_wrapper.log_sha256);
  assert.equal(receipt.environment.INSTA_UPDATE, "no");
  assert.ok(receipt.passed.includes("inputs"));
  const snapshot = pinnedFile(fixture!.snapshot);
  assert.equal(hash(snapshot), fixture!.snapshot_sha256, fixture!.snapshot);
  const sections = snapshot.toString().split("==== AST ====\n");
  assert.equal(sections.length, 2, fixture!.id);
  return nativePatternOrigins(sections[1]!.split("\n==== ")[0]!, source);
}

const [, , mode] = Bun.argv;
assert.ok(mode === "--native" || mode === "--krs");
const patterns = mode === "--native" ? await native() : (await typedPatternObserver())(source, fixture.id);
const observation = { source_sha256: fixture.source_sha256, patterns };
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
