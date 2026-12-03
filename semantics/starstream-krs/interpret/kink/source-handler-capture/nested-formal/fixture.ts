import assert from "node:assert/strict";
import { join, resolve } from "node:path";

export const packageDirectory = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../.."));
export const testName = "Nested formal capture";
export const capture = "nested-formal.star";
export const control = "nested-formal-control.star";
const sourceDigests = {
  [capture]: "2c0007e0f264cc4285027ef302c827830e29c5fe48f4eeb850efc5c2cdbb8d9a",
  [control]: "3dad87b594bb93d9f068ef10de29f4c1754b65da71fb68838fdc2aaf75630284",
};
export type Fixture = keyof typeof sourceDigests;
export function sourcePath(entry: Fixture) {
  return join(import.meta.dir, "fixtures", entry);
}
export async function source(entry: Fixture) {
  const bytes = await Bun.file(sourcePath(entry)).bytes();
  assert.equal(new Bun.CryptoHasher("sha256").update(bytes).digest("hex"), sourceDigests[entry]);
  return bytes;
}
export const target = (entry: Fixture) => ({ module: entry, index: 0 });
