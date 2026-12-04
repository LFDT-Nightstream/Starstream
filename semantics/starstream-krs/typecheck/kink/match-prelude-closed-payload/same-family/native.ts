import assert from "node:assert/strict";
import { join } from "node:path";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { pgm: { $text: string } };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(typeof inputs.pgm.$text, "string");

const receipt = await Bun.file(join(import.meta.dir, "NATIVE-RECEIPT.json")).json() as {
  starstream: string;
  observerSha256: string;
  cases: { source: string; sourceSha256: string; nativeOutputSha256: string }[];
};
assert.equal(receipt.starstream, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");
const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen 583a module checker");
assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"), receipt.observerSha256);

const source = Buffer.from(inputs.pgm.$text);
const digest = Bun.CryptoHasher.hash("sha256", source, "hex");
const fixture = receipt.cases.find(({ sourceSha256 }) => sourceSha256 === digest);
assert.ok(fixture, "Expected exact source bytes from a frozen receipt");
const fixtures = join(import.meta.dir, "fixtures");
const entry = join(fixtures, fixture.source);
assert.deepEqual(source, Buffer.from(await Bun.file(entry).bytes()));

const native = Bun.spawnSync([oracle, entry, fixtures]);
assert.equal(native.exitCode, 0, native.stderr.toString());
assert.equal(Bun.CryptoHasher.hash("sha256", native.stdout, "hex"), fixture.nativeOutputSha256);
const result = JSON.parse(native.stdout.toString());
assert.deepEqual(result.diagnostics, [{ code: "E0008", kind: "error", module: fixture.source }]);
console.log(JSON.stringify({ end: "rejected", message: "E0008", readings: [] }));
