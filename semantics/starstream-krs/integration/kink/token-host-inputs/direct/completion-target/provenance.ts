import { resolve } from "node:path";
import { frozenObserverSource } from "../../../../../kink-evidence";

export const pin = "583a8b2511f3ada84e9d10e2977b357e8bbc468a";
export const repository = resolve(import.meta.dir, "../../../../../../..");
export const nativeSource = frozenObserverSource("semantics/starstream-krs/integration/kink/token-host-inputs/native.rs",
  "36184df6d4e525d703597c239efa2856c6c04971341709f6411c6efaadadd4bd");
export const launcher = resolve(import.meta.dir, "native-launch.rs");

async function digest(file: string) {
  return new Bun.CryptoHasher("sha256").update(await Bun.file(file).arrayBuffer()).digest("hex");
}

export async function provenance(executable: string) {
  const [observer_sha256, launcher_sha256] = await Promise.all([digest(executable), digest(launcher)]);
  const source_sha256 = new Bun.CryptoHasher("sha256").update(nativeSource).digest("hex");
  return { native_revision: pin, observer_sha256, source_sha256, launcher_sha256 };
}
