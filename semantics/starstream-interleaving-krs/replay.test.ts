import { expect, test } from "bun:test";
import {
  centeredWord, commitmentModulus, commitmentWord, replayModulus,
  replayScheduled, replayWord, verifyScheduled,
} from "./replay";

test("the two field encodings agree only over the canonical replay domain", () => {
  const half = replayModulus / 2n;
  for (const n of [0n, 1n << 53n, (1n << 53n) + 1n, half, half + 1n, replayModulus - 1n]) {
    for (const wire of [n, n.toString(), JSON.rawJSON(n.toString())]) {
      expect(replayWord(centeredWord(wire))).toBe(n);
      expect(commitmentWord(wire)).toBe(n);
    }
  }
  expect(centeredWord(half + 1n)).toBe(-half);
  expect(centeredWord(replayModulus - 1n)).toBe(-1n);
  for (const n of [replayModulus, replayModulus + 1n, commitmentModulus - 1n]) {
    expect(() => centeredWord(n)).toThrow();
    expect(commitmentWord(n)).toBe(n);
  }
  for (const n of [-1n, Number.MAX_SAFE_INTEGER + 1, commitmentModulus, commitmentModulus + 1n]) {
    expect(() => centeredWord(n)).toThrow();
    expect(() => commitmentWord(n)).toThrow();
  }
  expect(() => replayWord(half + 1n)).toThrow();
  expect(() => replayWord(-half - 1n)).toThrow();
});

const unit = [0, 0, 0, 0];
const root = [1, 0, 0, 0, 0, 0, 0, 0];
const child = [2, 0, 0, 0, 0, 0, 0, 0];
const method = [3, 0, 0, 0, 0, 0, 0, 0];
const entry = { script: root, resource_ids: [1, 0, 0, 0], arguments: unit };
const storage = [replayModulus - 1n, 2, 3, 4];
const statement = {
  entry, signers: [], inputs: [{ methods: [method], storage }],
  outputs: [], input_tokens: [], output_tokens: [],
};
const empty = { kinds: 0, handles: unit };
const resource = (handle: number) => ({ kinds: 1, handles: [handle, 0, 0, 0] });
const enter = (method: number[], resources = empty) => ({ event: "enter_call", method, resources, arguments: unit });
const returned = { event: "return", result: unit };
const receive = { event: "receive_call_result", result: unit };
const finalize = { event: "finalize_coordinator" };
const steps = [
  { event: "set_storage", kind: "utxo", storage, entry_handle: 7 },
  { event: "preload_method", method },
  { event: "begin_execution", ...entry },
  enter(root, resource(7)),
  { event: "call_coordinator", resources: resource(7), script: child, arguments: unit },
  enter(child, resource(11)),
  { event: "call_method", resource: 11, method, arguments: unit },
  enter(method),
  { event: "yield_begin" },
  returned, receive, returned, receive, returned,
  { event: "skip_consumed" }, finalize, finalize, { event: "finish_transaction" },
];

test("packed ID 1 forwards through handles 7 and 11 and is consumed", () => {
  const capture = { steps, statement };
  const result = replayScheduled(capture);
  if (result.outcome !== "replayed") throw new Error(`Disabled at ${result.index}`);
  expect(result.outputStart).toBe(14);
  expect(result.pending_resources).toEqual(unit);
  expect(result.state.State.live).toEqual([[{ Utxo: { id: 0 } }, false]]);
  expect(result.registry).toEqual([[{ Utxo: { id: 0 } }, []]]);
  expect(result.loaded_methods).toEqual([[method]]);
  expect(verifyScheduled(capture)).toEqual({ outcome: "verified" });
}, 60_000);

test("KRS and Quint stop on the same missing resource binding", () => {
  for (const [index, identity] of [[3, root], [5, child]] as const) {
    const capture = { steps: steps.with(index, enter(identity)), statement };
    const refusal = { outcome: "disabled", index };
    expect(replayScheduled(capture)).toEqual(refusal);
    expect(verifyScheduled(capture)).toEqual(refusal);
  }
}, 120_000);
