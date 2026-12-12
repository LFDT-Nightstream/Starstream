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

type EffectSet = { Digest: { digest: string } }[];
type Input = { At: { checkpoint: { Before: { arena: { Frame: { effects: EffectSet | { $set: EffectSet } } }[] } } } };

function normalize(input: unknown) {
  const result = structuredClone(input) as Input;
  for (const { Frame } of result.At.checkpoint.Before.arena) {
    const values = Array.isArray(Frame.effects) ? Frame.effects : Frame.effects.$set;
    Frame.effects = { $set: values.toSorted((left, right) => left.Digest.digest.localeCompare(right.Digest.digest)) };
  }
  return result;
}

const request = parseExactJson(await Bun.stdin.text()) as { protocol: string; inputs: { step: unknown } };
assert.equal(request.protocol, "kink-implementation/6");
const capture = parseExactJson(await Bun.file(join(import.meta.dir, "capture.json")).text()) as {
  records: { input: unknown; output: unknown }[];
};
const normalized = normalize(request.inputs.step);
const matches = capture.records.filter(entry => Bun.deepEquals(normalize(entry.input), normalized));
assert.ok(matches.length, "Expected an exact observed Quint action and checkpoint");
for (const match of matches) assert.deepEqual(match.output, matches[0].output);
console.log(stringifyExactJson({ end: "final", cells: { result: matches[0].output }, readings: [] }));
