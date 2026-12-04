import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";
import { defaultOracle, nativeSource, pin, sha256 } from "./provenance";

const builder = join(packageDirectory, "typecheck/kink/upstream/checked-facts/build-native.ts");
const built = Bun.spawn(["bun", builder, "--codegen", "--revision", pin, nativeSource, defaultOracle], {
  stdout: "inherit", stderr: "inherit",
});
assert.equal(await built.exited, 0, "Completion target handler compiler build failed");
await Bun.write(defaultOracle + ".provenance.json", JSON.stringify({
  starstream: pin,
  observer_source_sha256: await sha256(nativeSource),
  observer_sha256: await sha256(defaultOracle),
}, null, 2) + "\n");
