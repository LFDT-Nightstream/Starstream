import { join } from "node:path";
import { frozenObserverSource } from "../../../../kink-evidence";

export const fixture = join(import.meta.dir, "../reentry.star");
export const nativeSource = join(import.meta.dir, "../native.rs");
export const runtimeFixture = frozenObserverSource(
  "semantics/starstream-krs/integration/src/bin/starstream-native-oracle/runtime_fixture.rs",
  "bbb785f3c1a1265e4becf314d54ced0400524d6d0875f08a10f2c36e3a8c0745",
);
const originalReference = await Bun.file(join(import.meta.dir, "../target-pin-discrepancy.json")).json() as {
  fixture_sha256: string;
  reference_revision: string;
};
const completion = Bun.argv.includes("--completion-target");
const completionTarget = completion
  ? (Bun.TOML.parse(await Bun.file(join(import.meta.dir, "../../../../docs/semantics-roadmap.toml")).text()) as {
    completion_target: { starstream: string };
  }).completion_target.starstream
  : undefined;

export const reference = {
  ...originalReference,
  reference_revision: completionTarget ?? originalReference.reference_revision,
};
export const defaultOracle = join(import.meta.dir, completion ? "../completion-target/.native-oracle" : ".native-oracle");
export const oracleOverride = completion ? Bun.env.STARSTREAM_COMPLETION_HOST_FAILURE_ORACLE : Bun.env.STARSTREAM_TARGET_HOST_FAILURE_ORACLE;

export function sha256(bytes: ArrayBufferView | ArrayBuffer) {
  return new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
}

export async function sourceHashes() {
  const [main, input] = await Promise.all([nativeSource, fixture].map(path => Bun.file(path).arrayBuffer()));
  return {
    "native/main.rs": sha256(main),
    "native/runtime_common.rs": sha256(runtimeFixture),
    "reentry.star": sha256(input),
  };
}
