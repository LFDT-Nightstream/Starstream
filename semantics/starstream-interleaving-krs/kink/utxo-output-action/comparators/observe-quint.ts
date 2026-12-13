import assert from "node:assert/strict";
import { join } from "node:path";

function parseExactJson(text: string) {
  return JSON.parse(text, (_key, value, context) =>
    typeof value === "number" && !Number.isSafeInteger(value) && /^-?\d+$/.test(context.source)
      ? BigInt(context.source)
      : value);
}

function stringifyExactJson(value: unknown) {
  return JSON.stringify(value, (_key, item) => typeof item === "bigint" ? JSON.rawJSON(item.toString()) : item);
}

type Capture = { records: { program: unknown; result: unknown }[] };
const capture = parseExactJson(await Bun.file(join(import.meta.dir, "capture.json")).text()) as Capture;
const request = parseExactJson(await Bun.stdin.text()) as { protocol: string; inputs: { step: unknown } };
assert.equal(request.protocol, "kink-implementation/6");
const peers = capture.records.filter(row => Bun.deepEquals(row.program, request.inputs.step));
assert.ok(peers.length, "Expected an exact projected Quint action checkpoint");
for (const peer of peers) assert.deepEqual(peer.result, peers[0].result);
console.log(stringifyExactJson({ end: "final", cells: { result: peers[0].result }, readings: [] }));
