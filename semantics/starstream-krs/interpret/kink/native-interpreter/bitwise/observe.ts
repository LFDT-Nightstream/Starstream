import assert from "node:assert/strict";
import { reference } from "./reference";

const path = Bun.env.STARSTREAM_NATIVE_INTERPRETER;
assert.ok(path, "Set STARSTREAM_NATIVE_INTERPRETER to the pinned bitwise tree-walker observer");
const result = Bun.spawnSync([path, "--reference"], { stdin: "ignore" });
assert.equal(result.exitCode, 0, result.stderr.toString());
assert.equal(result.stdout.toString().trim(), reference);
await import("../observe-native");
