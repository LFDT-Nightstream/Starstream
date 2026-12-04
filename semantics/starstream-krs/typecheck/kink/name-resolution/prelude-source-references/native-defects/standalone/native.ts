import assert from "node:assert/strict";
import { join } from "node:path";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { pgm: { $text: string } };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(typeof inputs.pgm.$text, "string");

const bytes = Buffer.from(inputs.pgm.$text);
const sourceSha256 = Bun.CryptoHasher.hash("sha256", bytes, "hex");
const parent = join(import.meta.dir, "..");
const { cases } = await Bun.file(join(parent, "NATIVE-RECEIPT.json")).json() as {
  cases: { source: string; sourceSha256: string }[];
};
const fixture = cases.find((candidate) => candidate.sourceSha256 === sourceSha256);
assert.ok(fixture, "Expected exact source bytes from the frozen native receipt");
assert.ok(
  fixture.source === "different-option-carriers.star" || fixture.source === "nested-option-source-enum.star",
  "Expected one of the two standalone checker inputs",
);
assert.deepEqual(bytes, Buffer.from(await Bun.file(join(parent, "fixtures", fixture.source)).bytes()));

const request = { protocol, inputs: { entry_path: fixture.source, source: { $hex: bytes.toString("hex") } } };
const result = Bun.spawnSync(["bun", join(parent, "../observe.ts"), "--native-defect"], {
  stdin: Buffer.from(JSON.stringify(request)),
});
assert.equal(result.exitCode, 0, result.stderr.toString());
const answer = JSON.parse(result.stdout.toString());
assert.equal(answer.end, "rejected");
assert.equal(answer.message, "E0008");
console.log(JSON.stringify(answer));
