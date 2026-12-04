import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";

const roadmap = Bun.TOML.parse(await Bun.file(join(packageDirectory, "docs/semantics-roadmap.toml")).text()) as {
  completion_target: { starstream: string };
};
export const pin = roadmap.completion_target.starstream;
export const nativeSource = join(import.meta.dir, "native.rs");
export const defaultOracle = join(import.meta.dir, ".native-oracle");

export async function sha256(path: string) {
  const hash = new Bun.CryptoHasher("sha256");
  for await (const bytes of Bun.file(path).stream()) hash.update(bytes);
  return hash.digest("hex");
}
