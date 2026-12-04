import { buildNativeObserver } from "../build-native";
import { defaultOracle, nativeSource, reference, runtimeFixture, sha256, sourceHashes } from "./provenance";

await buildNativeObserver("starstream-target-host-failure-oracle", nativeSource, defaultOracle,
  runtimeFixture, reference.reference_revision);
const provenance = {
  native_pin: reference.reference_revision,
  observer_sha256: sha256(await Bun.file(defaultOracle).arrayBuffer()),
  source_hashes: await sourceHashes(),
};
await Bun.write(defaultOracle + ".provenance.json", JSON.stringify(provenance, null, 2) + "\n");
