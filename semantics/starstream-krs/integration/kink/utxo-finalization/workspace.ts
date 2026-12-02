import { join, resolve } from "node:path";

export const packageDirectory = Bun.env.STARSTREAM_KRS_DIR
  ? resolve(Bun.env.STARSTREAM_KRS_DIR)
  : resolve(import.meta.dir, "../../..");
export const runtimeEvidence = join(packageDirectory, "interpret/kink/multi-utxo-finalization");
export const integration = join(packageDirectory, "integration/kink/handoffs");
export const fixture: typeof import("../../../interpret/kink/multi-utxo-finalization/fixture") =
  await import(join(runtimeEvidence, "fixture.ts"));
