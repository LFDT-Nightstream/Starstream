import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { parseSource } from "../../../../../../syntax/run";

const fixtures = [
  "mutable-write-dual-use",
  "reachable-mutable-structured",
  "integer-same-width",
  "integer-dual-width",
  "product-polymorphic-binding",
  "named-record-monomorphic-binding",
  "unit-helper-selected",
  "rejected-binding-does-not-open-scheme",
];

type SourceReceipt = {
  pin: string;
  cases: { source: string; sha256: string }[];
};

const parent = join(import.meta.dir, "..");
const receipt: SourceReceipt = await Bun.file(join(parent, "scheme-controls-native.json")).json();
assert.equal(receipt.pin, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });

for (const fixture of fixtures) {
  const source = fixture + ".star";
  const reference = receipt.cases.find(candidate => candidate.source === source);
  assert.ok(reference, source);

  const path = join(parent, source);
  const digest = Bun.CryptoHasher.hash("sha256", await Bun.file(path).bytes(), "hex");
  assert.equal(digest, reference.sha256, source);

  const program = parseSource(path);
  await Bun.write(join(generated, fixture + ".json"), JSON.stringify(program) + "\n");
  await Bun.write(join(generated, fixture + ".toml"), [
    "[inputs]",
    'PGM = { "$data-file" = "' + fixture + '.json" }',
    'HELPER = "choose"',
    "",
  ].join("\n"));
}
