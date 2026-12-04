import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { buildNativeObserver } from "../../../../integration/kink/host-failure/build-native";
import { completion, harness, observerSource, sha256, sourceHashes } from "./completion";
import { repository } from "./fixture";

const output = Bun.env.STARSTREAM_COMPLETION_PERSISTED_CALLBACK_ORACLE ??
  join(import.meta.dir, ".native-completion-oracle");
const runtimeHarness = Bun.spawnSync(["git", "show", `${completion.starstream}:${harness}`], { cwd: repository });
assert.equal(runtimeHarness.exitCode, 0, runtimeHarness.stderr.toString());
assert.equal(sha256(runtimeHarness.stdout), completion.observer.harness_sha256);

const scratch = await mkdtemp(join(tmpdir(), "starstream-persisted-completion-observer-"));
try {
  const source = join(scratch, "native.rs");
  await Bun.write(source, await observerSource());
  await buildNativeObserver("starstream-completion-persisted-callback-oracle", source, output, undefined, completion.starstream);
  // buildNativeObserver uses the test harness from the same extracted archive by default.
  await Bun.write(output + ".provenance.json", JSON.stringify({
    native_pin: completion.starstream,
    observer_sha256: sha256(await Bun.file(output).arrayBuffer()),
    source_hashes: await sourceHashes(),
  }, null, 2) + "\n");
} finally {
  await rm(scratch, { recursive: true, force: true });
}
