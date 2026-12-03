import assert from "node:assert/strict";

export type Selector = readonly number[];
export type Stored = readonly (number | bigint)[];
export type Output = { utxo: number; storage: Stored; methods: Selector[] };
type Step =
  | { event: "get_storage"; storage: Stored }
  | { event: "read_abi"; method: Selector }
  | { event: "skip_consumed" | "finalize_coordinator" | "finish_transaction" };

export function attributeFinalization(
  steps: readonly Step[],
  allocationCount: number,
  coordinators: number,
  outputs: readonly Output[],
  decodeStorage: (storage: Stored, index: number) => Record<string, unknown>,
  decodeMethod: (method: Selector) => string,
) {
  const attributed = [];
  let slot = 0;
  let outputIndex = 0;
  let coordinator = 0;
  let methods: Selector[] = [];
  let finished = false;
  for (const step of steps) {
    assert.ok(!finished, "Finalization continued after finish_transaction");
    switch (step.event) {
      case "get_storage": {
        assert.equal(methods.length, 0, "Previous ABI read is pending");
        assert.ok(slot < allocationCount);
        const output = outputs[outputIndex];
        assert.equal(output?.utxo, slot);
        assert.deepEqual(output.storage, step.storage);
        attributed.push({ operation: step.event, slot, storage: decodeStorage(step.storage, outputIndex) });
        methods = output.methods.slice();
        outputIndex++;
        slot++;
        break;
      }
      case "read_abi": {
        assert.deepEqual(methods.shift(), step.method);
        attributed.push({ operation: step.event, slot: slot - 1, method: decodeMethod(step.method) });
        break;
      }
      case "skip_consumed": {
        assert.equal(methods.length, 0, "Previous ABI read is pending");
        assert.ok(slot < allocationCount);
        assert.ok(outputs[outputIndex] === undefined || outputs[outputIndex].utxo > slot);
        attributed.push({ operation: step.event, slot });
        slot++;
        break;
      }
      case "finalize_coordinator": {
        assert.equal(methods.length, 0);
        assert.equal(slot, allocationCount);
        assert.ok(coordinator < coordinators);
        attributed.push({ operation: step.event, coordinator });
        coordinator++;
        break;
      }
      case "finish_transaction": {
        assert.equal(methods.length, 0);
        assert.equal(slot, allocationCount);
        assert.equal(outputIndex, outputs.length);
        assert.equal(coordinator, coordinators);
        attributed.push({ operation: step.event });
        finished = true;
        break;
      }
      default:
        assert.fail("Unexpected step after the entry return");
    }
  }
  assert.ok(finished);
  return attributed;
}
