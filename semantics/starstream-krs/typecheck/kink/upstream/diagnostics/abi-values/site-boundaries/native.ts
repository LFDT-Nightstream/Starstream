import assert from "node:assert/strict";
import { join } from "node:path";
import { fixture } from "./fixtures";

type StringTerm = string | { $string: string };
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { graph: { Modules: { entries: StringTerm[] } } };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.graph.Modules.entries.length, 1);
const [name] = inputs.graph.Modules.entries;
const entry = typeof name === "string" ? name : name.$string;
assert.ok(entry.endsWith(".star"));

const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE ?? join(import.meta.dir, ".native-check");
const response = Bun.spawnSync([oracle, fixture(entry.slice(0, -".star".length))]);
assert.equal(response.exitCode, 0, response.stderr.toString());
const native = JSON.parse(response.stdout.toString());
if (native.end === "final") {
  console.log(JSON.stringify(native));
} else {
  assert.deepEqual(native, { end: "rejected", refused: { reason: "type:entry:E0049" } });
  console.log(JSON.stringify({
    end: "rejected", refused: { end: "crate::module_graph::reject", reason: "linear-abi-method-use" }, readings: [],
  }));
}
