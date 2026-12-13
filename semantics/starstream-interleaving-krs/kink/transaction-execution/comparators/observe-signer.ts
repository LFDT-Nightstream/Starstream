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

type Signer = number | bigint;
type Signers = Signer[] | { $set: Signer[] };
type Case = { inputs: { PGM: unknown; CHECKPOINT: ExecutionCheckpoint; SIGNERS: Signers }; result: unknown };
type Capture = { records: Case[] };
const capture = parseExactJson(await Bun.file(join(import.meta.dir, "signer-capture.json")).text()) as Capture;
const request = parseExactJson(await Bun.stdin.text()) as {
  protocol: string; inputs: { step: unknown; checkpoint: ExecutionCheckpoint; signers: Signers };
};
assert.equal(request.protocol, "kink-implementation/6");
const checkpoint = comparableExecutionState(request.inputs.checkpoint);
const signers = (value: Signers) => (Array.isArray(value) ? value : value.$set).map(String).sort();
const matches = capture.records.filter(({ inputs }) =>
  Bun.deepEquals(inputs.PGM, request.inputs.step) &&
  Bun.deepEquals(comparableExecutionState(inputs.CHECKPOINT), checkpoint) &&
  Bun.deepEquals(signers(inputs.SIGNERS), signers(request.inputs.signers)));
assert.ok(matches.length, "Expected an exact recorded signer-assertion checkpoint");
for (const entry of matches) assert.deepEqual(entry.result, matches[0].result);
console.log(stringifyExactJson({ end: "final", cells: { result: matches[0].result }, readings: [] }));
