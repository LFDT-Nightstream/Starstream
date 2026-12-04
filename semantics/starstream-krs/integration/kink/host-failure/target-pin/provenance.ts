import { join } from "node:path";

export const fixture = join(import.meta.dir, "../reentry.star");
export const nativeSource = join(import.meta.dir, "../native.rs");
export const runtimeFixture = join(import.meta.dir, "../../../src/bin/starstream-native-oracle/runtime_fixture.rs");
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
  const [main, host, input] = await Promise.all([nativeSource, runtimeFixture, fixture].map(path => Bun.file(path).arrayBuffer()));
  return {
    "native/main.rs": sha256(main),
    "native/runtime_common.rs": sha256(host),
    "reentry.star": sha256(input),
  };
}
