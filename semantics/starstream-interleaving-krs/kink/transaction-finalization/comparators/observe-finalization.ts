import assert from "node:assert/strict";
import { join } from "node:path";

const capture = await Bun.file(join(import.meta.dir, "finalization-capture.json")).json() as {
  records: { program: unknown; result: unknown }[];
};
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: { step: unknown } };
assert.equal(protocol, "kink-implementation/6");
const records = capture.records.filter(record => Bun.deepEquals(record.program, inputs.step));
assert.ok(records.length, "Expected an exact projected Quint checkpoint");
const reference = records[0].result;
for (const record of records) assert.deepEqual(record.result, reference);
console.log(JSON.stringify({ end: "final", cells: { result: reference }, readings: [] }));
