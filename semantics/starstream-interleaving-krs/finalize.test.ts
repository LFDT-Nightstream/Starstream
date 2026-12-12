import { expect, test } from "bun:test";
import { finalizeScheduled } from "./finalize";
import { replayScheduled, verifyScheduled } from "./replay";

// Leave one loaded UTXO untouched. Its ABI must come from the preloads.
const method = [7, 0, 0, 0, 0, 0, 0, 0];
const storage = [9, 0, 0, 0];
const unit = [0, 0, 0, 0];
const entry = { script: method, arguments: unit, resource_ids: [1, 0, 0, 0] };
const statement = {
  entry, inputs: [{ methods: [method], storage }], outputs: [{ utxo: 0, methods: [method], storage }],
  input_tokens: [], output_tokens: [], signers: [],
};
const steps = [
  { event: "set_storage", kind: "utxo", storage, entry_handle: 7 },
  { event: "preload_method", method },
  { event: "begin_execution", ...entry },
  { event: "enter_call", method, resources: { kinds: 1, handles: [7, 0, 0, 0] }, arguments: unit },
  { event: "return", result: unit },
  { event: "get_storage", storage },
  { event: "read_abi", method },
  { event: "finalize_coordinator" },
  { event: "finish_transaction" },
];

test("the first disabled output or finalization step agrees with Quint", () => {
  const execution = replayScheduled({ statement, steps });
  if (execution.outcome !== "replayed") throw new Error("unexpected execution refusal");
  expect(execution.outputStart).toBe(5);
  expect(finalizeScheduled({ statement, steps }, execution)).toEqual({
    outcome: "complete", outputs: 1, coordinator_cursor: 2,
  });
  expect(verifyScheduled({ statement, steps }).outcome).toBe("verified");
  for (const [index, replacement] of [
    [5, { event: "get_storage", storage: unit }],
    [6, { event: "read_abi", method: method.with(0, 8) }],
    [7, { event: "finish_transaction" }],
  ] as const) {
    const capture = { statement, steps: steps.with(index, { ...replacement }) };
    const refusal = { outcome: "disabled", index };
    expect(finalizeScheduled(capture, execution)).toEqual(refusal);
    expect(verifyScheduled(capture)).toEqual(refusal);
  }
}, 180_000);
