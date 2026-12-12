import assert from "node:assert/strict";
import { join } from "node:path";

function parseExactJson(text: string) {
  return JSON.parse(text, (_key, value, context) =>
    typeof value === "number" && !Number.isSafeInteger(value) && /^-?\d+$/.test(context.source)
      ? BigInt(context.source)
      : value);
}

type Capture = { records: { program: unknown; result: string }[] };
const capture = parseExactJson(await Bun.file(join(import.meta.dir, "completion-capture.json")).text()) as Capture;
const request = parseExactJson(await Bun.stdin.text()) as { protocol: string; inputs: { step: unknown } };
assert.equal(request.protocol, "kink-implementation/6");
const matches = capture.records.filter(row => Bun.deepEquals(row.program, request.inputs.step));
assert.ok(matches.length, "Expected a recorded frozen Quint checkpoint");
for (const row of matches) assert.equal(row.result, matches[0].result);
console.log(JSON.stringify({ end: "final", cells: { result: matches[0].result }, readings: [] }));
