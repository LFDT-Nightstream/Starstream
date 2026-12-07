import assert from "node:assert/strict";
import { join } from "node:path";
import { frozenObserverSource } from "../../../kink-evidence";

function digest(value: string) {
  return new Bun.CryptoHasher("sha256").update(value).digest("hex");
}

export async function prepareUtxoDriver(verifiedArchive: string, directory: string) {
  const runtime = "semantics/starstream-krs/integration/src/bin/starstream-native-oracle";
  const driver = frozenObserverSource(`${runtime}/execution.rs`,
    "d6fb343e26e8e99f9100adad446cf9f5700a43effbef46a11c3dfc74259e6241").toString();
  const fixture = frozenObserverSource(`${runtime}/runtime_fixture.rs`,
    "bbb785f3c1a1265e4becf314d54ced0400524d6d0875f08a10f2c36e3a8c0745").toString();
  const [compiler, launcher] = await Promise.all([
    Bun.file(join(verifiedArchive, "starstream-to-wasm/src/lib.rs")).text(),
    Bun.file(join(import.meta.dir, "driver.rs")).text(),
  ]);

  // The pin already defines this spelling policy but does not export it.
  const spelling = compiler.match(/\nfn to_kebab_case\(name: &str\) -> String \{[\s\S]*?\n\}/)?.[0];
  assert.ok(spelling, "Missing the verified compiler's private component-name function");

  const entry = join(directory, "driver.rs");
  await Promise.all([
    Bun.write(entry, launcher),
    Bun.write(join(directory, "execution.rs"), driver),
    Bun.write(join(directory, "runtime_fixture.rs"), fixture),
    Bun.write(join(directory, "compiler-spelling.rs"), spelling),
  ]);
  return { entry, sources: {
    driver_sha256: digest(driver),
    runtime_fixture_sha256: digest(fixture), spelling_sha256: digest(spelling), launcher_sha256: digest(launcher),
  } };
}
