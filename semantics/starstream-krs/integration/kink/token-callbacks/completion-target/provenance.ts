import { join, resolve } from "node:path";

export const pin = "583a8b2511f3ada84e9d10e2977b357e8bbc468a";
export const repository = resolve(import.meta.dir, "../../../../../..");
export const sources = {
  mint: resolve(import.meta.dir, "../../../../interpret/kink/token-host-mint/native.rs"),
  load: resolve(import.meta.dir, "../../../../interpret/kink/upstream/native-token-load-burn.rs"),
  launcher: join(import.meta.dir, "native-load.rs"),
};
export const nativePaths = (directory: string) => ({
  mint: join(directory, "host-token-mint"),
  load: join(directory, "host-token-load"),
});

async function digest(file: string) {
  return new Bun.CryptoHasher("sha256").update(await Bun.file(file).arrayBuffer()).digest("hex");
}

export async function provenance(directory: string) {
  const { mint, load } = nativePaths(directory);
  const [mint_sha256, load_sha256, mint_source_sha256, load_source_sha256, launcher_sha256] =
    await Promise.all([mint, load, sources.mint, sources.load, sources.launcher].map(digest));
  return { native_revision: pin, mint_sha256, load_sha256, mint_source_sha256, load_source_sha256, launcher_sha256 };
}
