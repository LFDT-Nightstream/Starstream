import { join } from "node:path";
import { parseArgs } from "node:util";
import { buildNativeObserver } from "../../../../starstream-krs/integration/kink/host-failure/build-native";
import { frozenObserverSource, readToml } from "../../../../starstream-krs/kink-evidence";

const starstreamKrs = join(import.meta.dir, "../../../../starstream-krs");
const { values } = parseArgs({
  args: Bun.argv.slice(2),
  options: { completion: { type: "boolean" }, output: { type: "string" } },
});
const { reference_target, completion_target } = await readToml<{
  reference_target: { starstream: string };
  completion_target: { starstream: string };
}>(
  join(starstreamKrs, "docs/semantics-roadmap.toml"),
);
const target = values.completion ? completion_target : reference_target;
const defaultOutput = values.completion ? ".native-completion-oracle" : ".native-oracle";
await buildNativeObserver("starstream-main-cardano-reentry-oracle", join(import.meta.dir, "native.rs"),
  values.output ?? join(import.meta.dir, defaultOutput),
  frozenObserverSource("semantics/starstream-krs/integration/src/bin/starstream-native-oracle/runtime_fixture.rs",
    "bbb785f3c1a1265e4becf314d54ced0400524d6d0875f08a10f2c36e3a8c0745"),
  target.starstream);
