import assert from "node:assert/strict";
import { join } from "node:path";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { graph: { Modules: { entries: (string | { $string: string })[] } } };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.graph.Modules.entries.length, 1);
const [entry] = inputs.graph.Modules.entries;
const name = typeof entry === "string" ? entry : entry.$string;
assert.match(name, /^[a-z-]+\.star$/);
const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE ?? join(import.meta.dir, ".native-check");
const result = Bun.spawnSync([oracle, join(import.meta.dir, "fixtures", name)]);
assert.equal(result.exitCode, 0, result.stderr.toString());
console.log(result.stdout.toString().trim());
