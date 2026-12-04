import { join } from "node:path";

export const pin = "583a8b2511f3ada84e9d10e2977b357e8bbc468a";
export const nativeSource = join(import.meta.dir, "../native.rs");
export const defaultOracle = join(import.meta.dir, ".native-oracle");

async function hash(path: string) {
  return new Bun.CryptoHasher("sha256").update(await Bun.file(path).arrayBuffer()).digest("hex");
}

export async function provenance(oracle: string) {
  const [observer_sha256, source_sha256] = await Promise.all([hash(oracle), hash(nativeSource)]);
  return { native_revision: pin, observer_sha256, source_sha256 };
}
