import assert from "node:assert/strict";
import type { Output } from "./suffix";

type Step = {
  event: string;
  constructor?: readonly number[];
  method?: readonly number[];
  resource?: number;
  arguments?: readonly unknown[];
  result?: readonly unknown[];
  storage?: readonly unknown[];
};
const unit = [0, 0, 0, 0];

export function instanceHistories(
  histories: readonly (readonly Step[])[],
  outputs: readonly Output[],
  initial: readonly unknown[],
  methodName: (selector: readonly number[]) => string,
) {
  const [coordinator, ...utxos] = histories;
  assert.equal(utxos.length, initial.length);
  const receives = coordinator.filter(step => step.event === "receive_new_resource_handle");
  const constructors = coordinator.filter(step => step.event === "new_utxo");
  assert.equal(receives.length, utxos.length);
  assert.equal(constructors.length, utxos.length);
  const slots = new Map(receives.map(({ resource }, slot) => [resource, slot]));
  assert.equal(slots.size, receives.length);
  function slotOf(step: Step) {
    assert.ok(step.resource !== undefined);
    const slot = slots.get(step.resource);
    assert.ok(slot !== undefined);
    return slot;
  }
  function methodOf(step: Step) {
    assert.ok(step.method);
    return methodName(step.method);
  }
  const [entry] = coordinator;
  assert.equal(entry.event, "enter_call");
  assert.deepEqual(entry.arguments, unit);
  let nextConstructor = 0;
  const caller = coordinator.map(step => {
    const { event } = step;
    switch (event) {
      case "enter_call":
        assert.equal(step, entry);
        return { event, entry: "example" };
      case "new_utxo":
        return { event, slot: nextConstructor++ };
      case "receive_new_resource_handle":
        return { event, slot: slotOf(step) };
      case "call_method":
        assert.deepEqual(step.arguments, unit);
        return { event, slot: slotOf(step), method: methodOf(step) };
      case "receive_call_result":
      case "return":
        assert.deepEqual(step.result, unit);
        return { event };
      default:
        throw new Error(`Unexpected coordinator event ${event}`);
    }
  });
  return [
    { owner: { Coord: 1 }, events: caller },
    ...utxos.map((history, slot) => {
      const [constructor] = history;
      assert.equal(constructor.event, "enter_constructor");
      assert.deepEqual(constructor.constructor, constructors[slot].constructor);
      assert.deepEqual(constructor.arguments, constructors[slot].arguments);
      const output = outputs.find(output => output.utxo === slot);
      const getters = history.filter(step => step.event === "get_storage");
      if (output) {
        assert.equal(getters.length, 1);
        assert.equal(getters[0], history.at(-1));
        assert.deepEqual(getters[0].storage, output.storage);
      } else {
        assert.deepEqual(getters, []);
      }
      const localEntries = history.filter(step => step.event === "enter_call");
      const dispatches = coordinator.filter(step => step.event === "call_method" && slotOf(step) === slot);
      assert.deepEqual(localEntries.map(methodOf), dispatches.map(methodOf));
      const events = history.map(step => {
        const { event } = step;
        switch (event) {
          case "enter_constructor":
            assert.equal(step, constructor);
            return { event, initial: initial[slot] };
          case "enter_call":
            assert.deepEqual(step.arguments, unit);
            return { event, method: methodOf(step) };
          case "register_method":
            return { event, method: methodOf(step) };
          case "return":
            assert.deepEqual(step.result, unit);
            return { event };
          case "get_storage":
          case "yield_begin":
            return { event };
          default:
            throw new Error(`Unexpected event in UTXO allocation ${slot}: ${event}`);
        }
      });
      return { owner: { Utxo: slot }, events };
    }),
  ];
}
