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

type Pairs<K, V> = [K, V][];
type ExecutionCheckpoint = { State: { live: { $map: Pairs<unknown, boolean> } | Pairs<unknown, boolean>; [key: string]: unknown } };
function ordered<K, V>(pairs: Pairs<K, V>) {
  return { $map: pairs.slice().sort(([left], [right]) => stringifyExactJson(left).localeCompare(stringifyExactJson(right))) };
}
function modelMap<K, V>(value: { $map: Pairs<K, V> } | Pairs<K, V>) {
  if (Array.isArray(value)) return ordered(value);
  if (Array.isArray(value.$map)) return ordered(value.$map);
  assert.deepEqual(value, {});
  return ordered([]);
}
function comparableExecutionState(state: ExecutionCheckpoint) {
  return { ...state.State, live: modelMap(state.State.live) };
}

type Capture = { cases: { checkpoint: ExecutionCheckpoint; result: unknown }[] };
const capture = parseExactJson(await Bun.file(join(import.meta.dir, "completion-capture.json")).text()) as Capture;
const request = parseExactJson(await Bun.stdin.text()) as {
  protocol: string; inputs: { step: string; checkpoint: ExecutionCheckpoint };
};
assert.equal(request.protocol, "kink-implementation/6");
assert.equal(request.inputs.step, "Complete");
const checkpoint = comparableExecutionState(request.inputs.checkpoint);
const peers = capture.cases.filter(({ checkpoint: input }) => Bun.deepEquals(comparableExecutionState(input), checkpoint));
assert.ok(peers.length, "Expected a frozen execution completion checkpoint");
for (const entry of peers) assert.deepEqual(entry.result, peers[0].result);
console.log(stringifyExactJson({ end: "final", cells: { result: peers[0].result }, readings: [] }));
