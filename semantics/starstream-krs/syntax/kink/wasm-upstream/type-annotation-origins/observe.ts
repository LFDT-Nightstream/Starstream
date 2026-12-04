import assert from "node:assert/strict";
import { basename, join, resolve } from "node:path";
import { snapshotOrigins } from "./native-snapshot";
import { typedOrigins } from "./typed-origins";
import type { Origin } from "./origins";

const repository = resolve(import.meta.dir, "../../../../../..");
const revision = "583a8b2511f3ada84e9d10e2977b357e8bbc468a";
const selector = "starstream-to-wasm/snapshots";
const logSha256 = "b3d897992f3549e498e4f5820bff8362d5f23c64fc9344ae8c354a17f1ff18c9";

function pinnedFile(path: string) {
  const git = Bun.spawnSync(["git", "-C", repository, "show", `${revision}:${path}`]);
  assert.equal(git.exitCode, 0, git.stderr.toString());
  return git.stdout;
}
const hash = (bytes: Buffer) => Bun.CryptoHasher.hash("sha256", bytes, "hex");

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry_path: string; source: { $hex: string }; needs_sha256lib?: boolean };
};
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^inputs\/[a-z_]+\.star$/);
const isHash = inputs.entry_path === "inputs/require_hash_preimage.star";
assert.equal(inputs.needs_sha256lib ?? false, isHash);
const wrapped = `starstream-to-wasm/tests/${inputs.entry_path}`;
if (isHash) assert.equal(pinnedFile(wrapped).toString(), "../../../examples/require_hash_preimage.star");
const source = pinnedFile(isHash ? "examples/require_hash_preimage.star" : wrapped);
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), source);
const [, , mode, projection = "exact"] = Bun.argv;
assert.ok(projection === "exact" || projection === "padded");
assert.ok(mode === "--native" || mode === "--krs");

async function native() {
  const baseline = Bun.TOML.parse(await Bun.file(join(repository, "semantics/starstream-krs/docs/native-baseline.toml")).text()) as {
    completion_target_snapshot_wrappers: {
      starstream: string; suite: string; wrapper_sha256: string; log_sha256: string;
      environment: { INSTA_UPDATE: string }; passed: string[];
    };
  };
  const receipt = baseline.completion_target_snapshot_wrappers;
  assert.equal(receipt.starstream, revision);
  assert.equal(receipt.suite, selector);
  assert.equal(receipt.wrapper_sha256, hash(pinnedFile("starstream-to-wasm/tests/snapshots.rs")));
  assert.equal(receipt.log_sha256, logSha256);
  assert.equal(receipt.environment.INSTA_UPDATE, "no");
  assert.ok(receipt.passed.includes("inputs"));
  const snapshot = pinnedFile(`starstream-to-wasm/tests/snapshots/inputs@${basename(inputs.entry_path)}.snap`).toString();
  const sections = snapshot.split("==== AST ====\n");
  assert.equal(sections.length, 2, inputs.entry_path);
  return snapshotOrigins(sections[1]!.split("\n==== ")[0]!, source);
}

const origins = mode === "--native" ? await native() : await typedOrigins(source, inputs.entry_path);
if (inputs.entry_path === "inputs/tuple.star") {
  const padded = origins.tuples.find(tuple => tuple.range[0] === 30);
  assert.ok(padded);
  assert.deepEqual(padded.range, mode === "--native" ? [30, 42] : [30, 41]);
  assert.equal(padded.spelling, mode === "--native" ? "(bool, i64) " : "(bool, i64)");
  origins.tuples = projection === "padded" ? [padded] : origins.tuples.filter(tuple => tuple !== padded);
}
function ordered({ owner, range, spelling }: Origin) {
  return { owner: { kind: owner.kind, spelling: owner.spelling, range: owner.range }, spelling, range };
}

if (projection === "padded") {
  assert.equal(inputs.entry_path, "inputs/tuple.star");
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(origins.tuples.map(ordered)) }, readings: [] }));
  process.exit(0);
}
const observation = {
  source_sha256: hash(source),
  identifiers: origins.identifiers.map(ordered),
  exact_tuple_wrappers: origins.tuples.map(ordered),
};
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
