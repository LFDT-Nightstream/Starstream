import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { join, resolve } from "node:path";
import { readToml } from "../../../kink-evidence";
import { parseInterleaverJson, type Root } from "../handoffs/interleave";

type UnitCase = { id: string; file: string; sha256: string };
type Assertion = { id: string } & (
  { kind: "digest-inequality"; left: string; right: string }
  | { kind: "refusal"; case: string; native_refusal: string }
);
type Manifest = {
  starstream_revision: string;
  native_source: string;
  native_source_sha256: string;
  native_selector: string;
  observer_mode: "--commitment";
  cases: UnitCase[];
  assertions: Assertion[];
};
type Observation = { digest: Root } | { refused: string };

const repository = resolve(import.meta.dir, "../../../../..");
const unit = join(import.meta.dir, "fixtures/native-unit");
const manifest = await readToml<Manifest>(join(unit, "relations.toml"));
const oracle = Bun.env.STARSTREAM_DIGEST_BOUNDARY_ORACLE;
assert.ok(oracle, "Set STARSTREAM_DIGEST_BOUNDARY_ORACLE to the pinned proof-free observer");

const nativeSource = Bun.spawnSync(["git", "show", `${manifest.starstream_revision}:${manifest.native_source}`], {
  cwd: repository,
});
assert.equal(nativeSource.exitCode, 0, nativeSource.stderr.toString());
const sha256 = (bytes: Uint8Array) => createHash("sha256").update(bytes).digest("hex");
assert.equal(sha256(nativeSource.stdout), manifest.native_source_sha256, "Pinned native test source");

const { program: programs } = await readToml<{
  program: { id: string; inputs: { source: { "$file": string }; test_name?: string } }[];
}>(join(import.meta.dir, "FLOW.toml"));
const targets = new Map(programs.map(program => [program.id, program.inputs]));
const native = new Map<string, Observation>();
const programId = (caseId: string) => `${manifest.native_selector}/${caseId}`;
const observe = (mode: "--commitment" | "--fold", bytes: Uint8Array, id: string): Observation => {
  const run = Bun.spawnSync([oracle, mode], { stdin: bytes });
  assert.equal(run.exitCode, 0, `${id}: ${run.stderr}`);
  return parseInterleaverJson(run.stdout.toString());
};

const emptySelector = "transaction_commitment::tests::empty_transaction_frames_coordinator_and_finish";
const emptyFile = join(import.meta.dir, "fixtures/empty-transaction.json");
const emptyInput = targets.get(emptySelector);
assert.ok(emptyInput);
assert.equal(emptyInput.test_name, emptySelector);
assert.equal(resolve(repository, emptyInput.source.$file), emptyFile);
const emptyBlocks = [
  [0x53540008, 1, 2, 3, 4, 5, 6, 7],
  [8, 21, 22, 23, 24, 0, 0, 0],
  [0x53540006, 4, 11, 12, 13, 14, 0, 0],
  [0x53540007, 0, 0, 0, 0, 0, 0, 0],
];
const empty = observe("--commitment", await Bun.file(emptyFile).bytes(), emptySelector);
assert.ok("digest" in empty);
assert.deepEqual(empty, observe("--fold", Buffer.from(JSON.stringify(emptyBlocks)), emptySelector));

for (const item of manifest.cases) {
  const file = join(unit, item.file);
  const bytes = Buffer.from(await Bun.file(file).arrayBuffer());
  assert.equal(sha256(bytes), item.sha256, file);
  const inputs = targets.get(programId(item.id));
  assert.ok(inputs, item.id);
  assert.equal(inputs.test_name, manifest.native_selector, item.id);
  assert.equal(resolve(repository, inputs.source.$file), file, item.id);
  native.set(item.id, observe(manifest.observer_mode, bytes, item.id));
}

for (const assertion of manifest.assertions) {
  if (assertion.kind === "digest-inequality") {
    const left = native.get(assertion.left);
    const right = native.get(assertion.right);
    assert.ok(left && "digest" in left && right && "digest" in right, assertion.id);
    assert.notDeepEqual(left.digest, right.digest, assertion.id);
  } else {
    assert.deepEqual(native.get(assertion.case), { refused: assertion.native_refusal }, assertion.id);
  }
}

const nativeOnly = Bun.argv.includes("--native-only");
if (!nativeOnly) {
  const lock = await readToml<{ compare: { check: { check: string; program: string; verdict: string }[] } }>(
    join(import.meta.dir, "kink.lock"),
  );
  const holds = new Set(lock.compare.check
    .filter(check => check.check === "verifier-commitment-agrees" && check.verdict === "holds")
    .map(check => check.program));
  assert.ok(holds.has(emptySelector), emptySelector);
  for (const item of manifest.cases) assert.ok(holds.has(programId(item.id)), programId(item.id));
}
console.log(JSON.stringify({
  selectors: [emptySelector, manifest.native_selector],
  cases: native.size + 1,
  nativeAssertions: manifest.assertions.length + 1,
  matchingKinkCases: nativeOnly ? null : native.size + 1,
}));
