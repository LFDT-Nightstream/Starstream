import assert from "node:assert/strict";
import { join } from "node:path";
import { isDeepStrictEqual } from "node:util";
import { argumentsFor, cases, entry, target, type Variant } from "./fixture";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry: string; invocations: { CallExport?: { name: string; arguments: unknown[] } }[] };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry, entry);
assert.equal(inputs.invocations.length, 1);
const call = inputs.invocations[0]?.CallExport;
assert.ok(call);
assert.equal(call.name, target);
const fixture = cases.find((item) => isDeepStrictEqual(call.arguments, argumentsFor(item)));
assert.ok(fixture, "Expected logical arguments for a supported original option_result probe");

function lowerVariant({ Variant: { index, fields } }: Variant) {
  // The pinned core export has one i32 tag and i64 payload carrier per variant.
  const [payload = 0] = fields;
  return [String(index), String(typeof payload === "boolean" ? Number(payload) : payload)];
}
const run = Bun.spawnSync([Bun.env.WASMTIME ?? "wasmtime", "run", "-W", "unknown-imports-trap=y",
  "--invoke", target, join(import.meta.dir, "generated/native-core.wat"),
  ...lowerVariant(fixture.option), ...lowerVariant(fixture.result)]);
if (run.exitCode !== 0) throw new Error(run.stderr.toString());
assert.equal(run.stdout.toString().trim(), "", "Expected the original core export to return no values");
console.log(JSON.stringify({
  end: "final",
  cells: {
    outcome: "completed", reason: "",
    guest_outcome: { Returned: { ty: "Unit", value: "Unit", resources: {} } },
  },
  readings: [],
}));
