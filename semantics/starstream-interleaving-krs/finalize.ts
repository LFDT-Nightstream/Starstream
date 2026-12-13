import assert from "node:assert/strict";
import { centeredWord, replayScheduled, runInterleaving } from "./replay";

type Execution = Extract<ReturnType<typeof replayScheduled>, { outcome: "replayed" }>;
type Event = { event: string; storage?: unknown[]; method?: number[] };
type Statement = {
  inputs: { methods: readonly (readonly number[])[] }[];
  outputs: { utxo: number; methods: readonly (readonly number[])[]; storage: readonly unknown[] }[];
  input_tokens: unknown[];
  output_tokens: unknown[];
};

const disabled = (index: number) => ({ outcome: "disabled" as const, index });
const abi = (method?: readonly number[]) => method ? { Method: { method } } : "Absent";

// Carry the actual post-execution registry, liveness and cursor updates across
// both facets. Transaction-context coordinator 0 has no finalization event.
export function finalizeScheduled(capture: { steps: readonly unknown[]; statement: Statement }, execution: Execution) {
  const { statement: tx } = capture;
  const steps = capture.steps as readonly Event[];
  const { State: state } = execution.state;
  const { next_utxo_id: next_utxo, next_coordinator_id: next_coordinator, next_token_id: next_token } = execution;
  assert.equal(next_token + tx.input_tokens.length + tx.output_tokens.length, 0, "UTXO-only finalization");
  const stack_empty = state.frames.length === 0;
  let scan = { cursor: 0, outputs_seen: 0, remaining: 0, ordinal: 0 };
  let coordinator_cursor = 1;
  let phase = state.phase;
  let i = execution.outputStart;
  for (; i < steps.length; i++) {
    const step = steps[i];
    if (step.event === "finalize_coordinator" || step.event === "finish_transaction") break;
    const { cursor, outputs_seen, ordinal } = scan;
    const checkpoint = { Before: { phase, stack_empty, next_utxo, ...scan } };
    const id = step.event === "read_abi" ? cursor - 1 : cursor;
    const live = state.live.find(([key]) => key.Utxo.id === id)?.[1];
    const registry = execution.registry.find(([key]) => key.Utxo.id === id)?.[1];
    const slot = live === false ? "Consumed" : live && registry ? { Live: { abi_count: registry.length } } : "Unavailable";
    let action;
    if (step.event === "get_storage") {
      const output = tx.outputs[outputs_seen];
      const declaration = output ? { Output: {
        slot: output.utxo, storage: output.storage.map(centeredWord), methods: output.methods,
      } } : "Absent";
      assert.equal(step.storage?.length, 4);
      action = { Get: { checkpoint, slot, declaration, storage: step.storage!.map(centeredWord) } };
    } else if (step.event === "skip_consumed") {
      action = { Skip: { checkpoint, slot } };
    } else if (step.event === "read_abi") {
      action = { Read: { checkpoint, registered: abi(registry?.[ordinal]),
        declared: abi(tx.outputs[outputs_seen - 1]?.methods[ordinal]), method: step.method } };
    } else return disabled(i);
    const result = runInterleaving("utxo-output-action", { PGM: action }) as "Disabled" | { Advanced: typeof scan };
    if (result === "Disabled") return disabled(i);
    scan = result.Advanced;
  }

  for (; i < steps.length; i++) {
    const event = steps[i].event;
    if (event !== "finalize_coordinator" && event !== "finish_transaction") return disabled(i);
    const checkpoint = { End: {
      phase, call_stack_empty: stack_empty, abi_remaining: scan.remaining, output_cursor: scan.cursor,
      next_utxo, next_token, coordinator_cursor, next_coordinator, outputs_seen: scan.outputs_seen,
      output_count: tx.outputs.length, loaded_methods: execution.loaded_methods, input_methods: tx.inputs.map(x => x.methods),
    } };
    const op = event === "finish_transaction" ? "Finish" : "Coordinator";
    const result = runInterleaving("transaction-finalization", { PGM: { [op]: { checkpoint } } }) as
      "Disabled" | { Advanced: { phase: string; coordinator_cursor: number } };
    if (result === "Disabled") return disabled(i);
    ({ phase, coordinator_cursor } = result.Advanced);
  }
  const complete = runInterleaving("transaction-finalization", { PGM: { Complete: {
    phase, next_token, input_count: tx.inputs.length, input_owners: [],
    output_utxos: tx.outputs.map(output => output.utxo), output_tokens: [],
  } } });
  if (complete === "Disabled") return disabled(i);
  assert.equal(complete, "Complete");
  return { outcome: "complete" as const, outputs: scan.outputs_seen, coordinator_cursor };
}
