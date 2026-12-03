import assert from "node:assert/strict";
import { join } from "node:path";
import { isDeepStrictEqual } from "node:util";
import { cases, entry, target } from "./fixture";

const { protocol, inputs } = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry, entry);
assert.equal(inputs.invocations.length, 1);
const { CallExport: invocation } = inputs.invocations[0];
assert.equal(invocation.name, target);
assert.equal(invocation.arguments.length, 1);
const [argument] = invocation.arguments;
const original = cases.find((item) => isDeepStrictEqual(item.argument, argument));
assert.ok(original, "Expected an Option input from this original-fixture scope");
const { index, fields } = original.argument.Variant;
const run = Bun.spawnSync([Bun.env.WASMTIME ?? "wasmtime", "run", "-W", "unknown-imports-trap=y", "--invoke",
  target.replaceAll("_", "-"), join(import.meta.dir, "generated/native-core.wat"), String(index), String(fields[0] ?? 0)]);
if (run.exitCode !== 0) throw new Error(run.stderr.toString());
const observed = run.stdout.toString().trim();
assert.match(observed, /^-?\d+$/);
const value = Number(observed);
assert.ok(Number.isSafeInteger(value));
console.log(JSON.stringify({
  end: "final",
  cells: { outcome: "completed", reason: "", guest_outcome: { Returned: { ty: "I64", value, resources: {} } } },
  readings: [],
}));
