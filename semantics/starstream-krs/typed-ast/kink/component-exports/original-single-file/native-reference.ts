import { join, resolve } from "node:path";

export const pin = "583a8b2511f3ada84e9d10e2977b357e8bbc468a";
export const repository = resolve(import.meta.dir, "../../../../../..");
export const nativeSource = join(import.meta.dir, "native.rs");
export const defaultOracle = join(import.meta.dir, ".native-coordinator-wit");

export function pinnedFile(path: string): Buffer {
  const result = Bun.spawnSync(["git", "-C", repository, "show", `${pin}:${path}`]);
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  return result.stdout;
}

export async function sha256(path: string) {
  return Bun.CryptoHasher.hash("sha256", await Bun.file(path).bytes(), "hex");
}

export async function observerIdentity(binary: string, source = nativeSource) {
  return { native_revision: pin, observer_source_sha256: await sha256(source), binary_sha256: await sha256(binary) };
}
