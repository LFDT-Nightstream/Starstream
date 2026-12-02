import { join, resolve } from "node:path";

export const language = Bun.env.STARSTREAM_KRS_DIR
  ? resolve(Bun.env.STARSTREAM_KRS_DIR)
  : resolve(import.meta.dir, "../../../starstream-krs");
export const handoff = join(language, "integration/kink/handoffs");
export const replayEvidence = join(language, "integration/kink/utxo-finalization");
export const exampleEvidence = join(language, "interpret/kink/multi-utxo-finalization");
export const nativeScheduler = Bun.env.STARSTREAM_NATIVE_ORACLE
  ?? join(language, "target/debug/starstream-native-oracle");
export const fixture = await import(join(exampleEvidence, "fixture.ts"));
