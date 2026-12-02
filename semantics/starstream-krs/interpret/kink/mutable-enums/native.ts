import assert from "node:assert/strict";
import { join } from "node:path";
import { isDeepStrictEqual } from "node:util";
import { cases, target } from "./fixtures";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry: string; invocations: { CallExport?: { name: string; arguments: unknown[] } }[] };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.invocations.length, 1);
const call = inputs.invocations[0].CallExport;
assert.equal(call?.name, target);
const item = cases.find((entry) => entry.entry === inputs.entry && isDeepStrictEqual(entry.arguments, call?.arguments));
assert.ok(item, "Expected a declared enum readback invocation");
const oracle = Bun.env.STARSTREAM_NATIVE_COMPONENT_ORACLE;
assert.ok(oracle, "Set STARSTREAM_NATIVE_COMPONENT_ORACLE to the pinned native component observer");
const bytes = await Bun.file(join(import.meta.dir, "fixtures", item.entry)).arrayBuffer();
const capture = Bun.spawnSync([oracle, "--ordinary-helper-exports"], {
  stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
    source: { $hex: Buffer.from(bytes).toString("hex") }, entry_path: item.entry, target: call,
  } })),
});
assert.equal(capture.exitCode, 0, capture.stderr.toString());
await Bun.write(Bun.stdout, capture.stdout);
