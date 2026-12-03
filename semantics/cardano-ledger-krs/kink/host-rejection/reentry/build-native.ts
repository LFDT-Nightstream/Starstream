import { join } from "node:path";
import { buildNativeObserver } from "../../../../starstream-krs/integration/kink/host-failure/build-native";

await buildNativeObserver("starstream-main-cardano-reentry-oracle", join(import.meta.dir, "native.rs"),
  join(import.meta.dir, ".native-oracle"),
  join(import.meta.dir, "../../../../starstream-krs/integration/src/bin/starstream-native-oracle/runtime_fixture.rs"));
