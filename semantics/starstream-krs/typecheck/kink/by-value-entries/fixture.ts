import assert from "node:assert/strict";
import { join, resolve } from "node:path";

export const packageDirectory = Bun.env.STARSTREAM_KRS_DIR
  ? resolve(Bun.env.STARSTREAM_KRS_DIR)
  : resolve(import.meta.dir, "../../..");
export const repository = resolve(packageDirectory, "../..");
export const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const selector = "scripts_with_by_value_signatures_can_be_an_entry";
export const original = "starstream-proving-runtime/tests/coordinator_calls.rs";
export const fixtures = [
  { entry: "by-value-utxo.star", sha256: "c7388ad109bbbf47449f056bb0bfdb6bffa6e9db0fc8d23815cc8bf35e70fd6a",
    carriers: ["I32"] },
  { entry: "by-value-pair.star", sha256: "e1ec6126e8ee39d26864be3fdd516e248548e1b5b03e7d28e672a3f2dec1d6cc",
    carriers: ["I64", "I64"] },
] as const;

export function sourceDigest(bytes: Uint8Array) {
  return new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
}

export async function verifyFixtures() {
  const blob = Bun.spawnSync(["git", "show", `${pin}:${original}`], { cwd: repository });
  assert.equal(blob.exitCode, 0, blob.stderr.toString());
  const body = blob.stdout.toString().split(`fn ${selector}() {`)[1];
  const sourceArray = body?.match(/^\s+for source in \[([\s\S]+?)\] \{/);
  assert.ok(sourceArray, "Expected the original test's source array");
  const sources = [...sourceArray[1].matchAll(/^\s*("[^"]+")\s*,\s*$/gm)].map((literal) => JSON.parse(literal[1]) as string);
  assert.equal(sources.length, fixtures.length);
  for (const [index, { entry, sha256 }] of fixtures.entries()) {
    const bytes = await Bun.file(join(import.meta.dir, "fixtures", entry)).bytes();
    assert.deepEqual(bytes, new TextEncoder().encode(sources[index]));
    assert.equal(sourceDigest(bytes), sha256);
  }
}

if (import.meta.main) await verifyFixtures();
