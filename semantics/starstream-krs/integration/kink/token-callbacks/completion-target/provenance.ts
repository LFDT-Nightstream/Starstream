import { join, resolve } from "node:path";
import { frozenObserverSource } from "../../../../kink-evidence";

export const pin = "583a8b2511f3ada84e9d10e2977b357e8bbc468a";
export const repository = resolve(import.meta.dir, "../../../../../..");
export const sources = {
  mint: resolve(import.meta.dir, "../../../../interpret/kink/token-host-mint/native.rs"),
  launcher: join(import.meta.dir, "native-load.rs"),
};
export const loadSource = frozenObserverSource("semantics/starstream-krs/interpret/kink/upstream/native-token-load-burn.rs",
  "9bce8befc10d0fdae5eef6511454fdfc33ebadd26ce36b134b44fe59ac1431c8");
export const nativePaths = (directory: string) => ({
  mint: join(directory, "host-token-mint"),
  load: join(directory, "host-token-load"),
});

async function digest(file: string) {
  return new Bun.CryptoHasher("sha256").update(await Bun.file(file).arrayBuffer()).digest("hex");
}

export async function provenance(directory: string) {
  const { mint, load } = nativePaths(directory);
  const [mint_sha256, load_sha256, mint_source_sha256, launcher_sha256] =
    await Promise.all([mint, load, sources.mint, sources.launcher].map(digest));
  const load_source_sha256 = new Bun.CryptoHasher("sha256").update(loadSource).digest("hex");
  return { native_revision: pin, mint_sha256, load_sha256, mint_source_sha256, load_source_sha256, launcher_sha256 };
}
