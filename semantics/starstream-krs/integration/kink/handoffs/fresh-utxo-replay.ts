import assert from "node:assert/strict";
import { logicalReplayEncoding, type Checkpoint } from "./guest-transaction";
import { methods, type InstanceEvent, type Root, type Step } from "./interleave";

export type FreshUtxoStep = Step
  | { event: "begin_execution" | "finalize_coordinator" | "finish_transaction" }
  | { event: "read_abi"; method: readonly number[] };

const unit: Root = [0, 0, 0, 0];

export function projectFreshUtxo(
  events: readonly InstanceEvent[], handle: number, checkpoint: Checkpoint, executionOnly: boolean,
  encoding = logicalReplayEncoding(),
) {
  const [root, create, constructor] = events;
  assert.ok(root && "Enter" in root && create && "Create" in create && constructor && "Enter" in constructor);
  let cursor = 3;
  const writes = new Map<string, unknown>();
  const recordWrites = () => {
    for (let event = events[cursor]; event && "Write" in event; event = events[++cursor]) {
      assert.equal(event.Write.handle, handle);
      writes.set(event.Write.field, event.Write.value);
    }
  };
  recordWrites();
  const suspended = events[cursor++];
  const bound = events[cursor++];
  assert.ok(suspended && "Suspend" in suspended && bound && "Receive" in bound);
  const caller = root.Enter.process;
  const utxo = { Utxo: { id: handle } };
  assert.ok("Coordinator" in caller && caller.Coordinator.id === 0);
  assert.deepEqual([create.Create.caller, bound.Receive.caller], [caller, caller]);
  assert.deepEqual([constructor.Enter.process, bound.Receive.callee], [utxo, utxo]);
  assert.deepEqual([create.Create.handle, suspended.Suspend.handle], [handle, handle]);
  assert.deepEqual(bound.Receive.value, { Handle: { id: handle, resource: checkpoint.resource } });
  assert.deepEqual(constructor.Enter.target, create.Create.constructor);
  assert.deepEqual(constructor.Enter.arguments, create.Create.arguments);
  assert.deepEqual(suspended.Suspend.methods, checkpoint.methods);

  const constructorId = encoding.target(create.Create.constructor);
  const constructorArguments = encoding.arguments(create.Create.constructor, create.Create.arguments);
  const registered = methods(checkpoint.resource, suspended.Suspend.methods, encoding);
  const rootSteps: Step[] = [
    { event: "enter_call", method: encoding.target(root.Enter.target), arguments: encoding.arguments(root.Enter.target, root.Enter.arguments) },
    { event: "new_utxo", constructor: constructorId, arguments: constructorArguments },
    { event: "receive_new_resource_handle", resource: handle },
  ];
  const utxoSteps: Step[] = [
    { event: "enter_constructor", constructor: constructorId, arguments: constructorArguments },
    ...registered.map(method => ({ event: "register_method" as const, method })),
    // The observed suspension publishes the constructor handle to the caller.
    { event: "return", result: unit },
  ];
  const calls: { arguments: unknown[] }[] = [];
  while (cursor < events.length - 1) {
    const call = events[cursor++];
    const entry = events[cursor++];
    assert.ok(call && "Call" in call && entry && "Enter" in entry);
    assert.deepEqual(call.Call.caller, caller);
    assert.deepEqual([call.Call.callee, entry.Enter.process], [utxo, utxo]);
    assert.deepEqual(call.Call.target, entry.Enter.target);
    assert.deepEqual(call.Call.arguments, entry.Enter.arguments);

    recordWrites();
    const event = events[cursor++];
    const received = events[cursor++];
    assert.ok(event && "Return" in event && received && "Receive" in received);
    assert.deepEqual(event.Return.process, utxo);
    assert.deepEqual([received.Receive.caller, received.Receive.callee], [caller, utxo]);
    assert.deepEqual([event.Return.ty, event.Return.value], [received.Receive.ty, received.Receive.value]);
    const selector = encoding.target(call.Call.target);
    const args = encoding.arguments(call.Call.target, call.Call.arguments);
    rootSteps.push(
      { event: "call_method", resource: handle, method: selector, arguments: args },
      { event: "receive_call_result", result: encoding.result(received.Receive.ty, received.Receive.value) },
    );
    utxoSteps.push(
      { event: "enter_call", method: selector, arguments: args },
      { event: "return", result: encoding.result(event.Return.ty, event.Return.value) },
    );
    calls.push({ arguments: call.Call.arguments });
  }
  const done = events[cursor];
  assert.ok(cursor === events.length - 1 && done && "Return" in done);
  assert.deepEqual(done.Return.process, caller);
  rootSteps.push({ event: "return", result: encoding.result(done.Return.ty, done.Return.value) });
  for (const [field, value] of writes) assert.deepEqual(value, checkpoint.storage[field]);
  if (!executionOnly) {
    const storage = encoding.storage(checkpoint.resource, new Map(Object.entries(checkpoint.storage)));
    utxoSteps.push({ event: "get_storage", storage });
  }
  return { instances: [rootSteps, utxoSteps], constructorArguments: create.Create.arguments, calls };
}

export function observeFreshUtxoPrefix(steps: FreshUtxoStep[]) {
  const [begin, entry, allocate, constructor] = steps;
  assert.ok(begin.event === "begin_execution" && entry.event === "enter_call" &&
    allocate.event === "new_utxo" && constructor.event === "enter_constructor");
  assert.deepEqual(allocate.constructor, constructor.constructor);
  assert.deepEqual(allocate.arguments, constructor.arguments);
  let cursor = 4;
  const registered: (readonly number[])[] = [];
  let step = steps[cursor++];
  while (step?.event === "register_method") {
    registered.push(step.method);
    step = steps[cursor++];
  }
  assert.ok(step?.event === "return");
  const returns: Root[] = [step.result];
  const bound = steps[cursor++];
  assert.ok(bound?.event === "receive_new_resource_handle");
  const calls = [];
  while (cursor < steps.length - 1) {
    const [call, enter, returned, received] = steps.slice(cursor, cursor + 4);
    assert.ok(call?.event === "call_method" && enter?.event === "enter_call" &&
      returned?.event === "return" && received?.event === "receive_call_result");
    assert.equal(call.resource, bound.resource);
    assert.deepEqual(call.method, enter.method);
    assert.deepEqual(call.arguments, enter.arguments);
    assert.deepEqual(returned.result, received.result);
    calls.push(call);
    returns.push(returned.result, received.result);
    cursor += 4;
  }
  const done = steps[cursor];
  assert.ok(cursor === steps.length - 1 && done?.event === "return");
  returns.push(done.result);
  return { entry, allocate, bound, registered, calls, returns };
}
