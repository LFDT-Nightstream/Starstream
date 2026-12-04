import assert from "node:assert/strict";
import { basename, dirname, join, resolve } from "node:path";

const expected = await Bun.file(join(import.meta.dir, "native-e0027.json")).json() as {
  starstream: string;
  oracle_sha256: string;
  source_sha256: string;
  diagnostics: { code: string; kind: string; module: string }[];
};
const source = resolve(import.meta.dir, "../known-boundaries/integer-all-byte-values.star");
const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen module checker");

async function sha256(path: string) {
  return new Bun.CryptoHasher("sha256").update(await Bun.file(path).arrayBuffer()).digest("hex");
}

const sourceHash = await sha256(source);
const executableHash = await sha256(oracle);
assert.equal(sourceHash, expected.source_sha256);
assert.equal(executableHash, expected.oracle_sha256);
const result = Bun.spawnSync([oracle, basename(source), dirname(source)], { cwd: dirname(source) });
assert.equal(result.exitCode, 0, result.stderr.toString());
const observed = JSON.parse(result.stdout.toString()) as { diagnostics: typeof expected.diagnostics };
assert.deepEqual(observed.diagnostics, expected.diagnostics);
console.log(JSON.stringify({
  starstream: expected.starstream,
  oracle_sha256: executableHash,
  source_sha256: sourceHash,
  diagnostics: observed.diagnostics,
}));
