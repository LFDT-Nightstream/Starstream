import { join, resolve } from "node:path";

export const pin = "583a8b2511f3ada84e9d10e2977b357e8bbc468a";
export const repository = resolve(import.meta.dir, "../../../../../..");
export const scoreSource = "examples/score.star";
export const nativeSources = {
  main: resolve(import.meta.dir, "../native.rs"),
  prefix: resolve(import.meta.dir, "../load-prefix/native.rs"),
  active: resolve(import.meta.dir, "../load-active/native.rs"),
  actions: resolve(import.meta.dir, "../load-active/actions.json"),
  terminal: resolve(import.meta.dir, "../load-terminal/native.rs"),
};
export const nativePaths = (directory: string) => ({
  main: join(directory, "score-runtime"),
  terminal: join(directory, "score-terminal"),
});

async function hashFiles(files: Record<string, string>) {
  return Object.fromEntries(await Promise.all(Object.entries(files).map(async ([name, path]) =>
    [name, new Bun.CryptoHasher("sha256").update(await Bun.file(path).arrayBuffer()).digest("hex")])));
}

export async function provenance(directory: string) {
  return { native_revision: pin, binaries_sha256: await hashFiles(nativePaths(directory)),
    sources_sha256: await hashFiles(nativeSources) };
}
