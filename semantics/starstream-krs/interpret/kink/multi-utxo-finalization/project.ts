import assert from "node:assert/strict";
import { utxoMethodTarget, type CallTarget, type Declaration } from "../../../integration/kink/handoffs/interleave";
import { entry } from "./fixture";

const unit = [0, 0, 0, 0];
const methods = ["increment", "finish"] as const;
type MethodName = typeof methods[number];
type Word = number[];
type Root = unknown[];
type NativeStep = { event: string; method?: Word; resource?: number; arguments?: Root; script?: Word;
  constructor?: Word; result?: Root; storage?: Root };
type Output = { utxo: number; storage: Root; methods: Word[] };
type StorageField = { name: string; carrier: string; value: number };
export type NativeCapture = {
  source_sha256: string;
  constructor: Word;
  constructor_boundaries: NativeStep[];
  method_names: Record<MethodName, Word>;
  histories: NativeStep[][];
  execution: NativeStep[];
  steps: NativeStep[];
  statement: { outputs: Output[] };
  storage: StorageField[][];
};

type Coordinator = { Coordinator: { id: number; declaration: Declaration } };
type Utxo = { Utxo: { id: number } };
type Receiver = Coordinator | Utxo;
type ActiveMethods = "End" | { Method: { name: string; rest: ActiveMethods } };
type GuestEvent = {
  Enter?: { process: Receiver; target: CallTarget; arguments: unknown[] };
  Call?: { caller: Receiver; callee: Utxo; target: CallTarget; arguments: unknown[] };
  Create?: { caller: Receiver; handle: number; constructor: Declaration; arguments: unknown[] };
  Retire?: { handle: number };
  Return?: { process: Receiver; ty: string; value: string };
  Receive?: { caller: Receiver; callee: Receiver; ty: string; value: string };
  Suspend?: { handle: number; point: number; methods: ActiveMethods };
};
type Resource = { Live: { resource: Declaration; point: number; methods: ActiveMethods; storage: { count: number } } }
  | { Retired: { resource: Declaration } };
export type GuestCapture = {
  class: string;
  cells: {
    outcome: string;
    guest: { trace: { instance_events: GuestEvent[] } };
    guest_outcome: { Returned: { resources: Record<string, Resource>; ty: string; value: string } };
  };
};

const allocs = <T>(items: T[], handle: (item: T) => number) => {
  const slots = new Map(items.map((item, slot) => [handle(item), slot]));
  assert.equal(slots.size, 3, "three independently allocated handles");
  return (id: number) => {
    const slot = slots.get(id);
    assert.notEqual(slot, undefined, "call refers to an observed allocation");
    return slot!;
  };
};

export function nativeFacts(native: NativeCapture) {
  assert.equal(native.histories.length, 4);
  const root = native.histories[0];
  const receives = root.filter((step: NativeStep) => step.event === "receive_new_resource_handle");
  assert.equal(receives.length, 3);
  const slotFor = allocs(receives, (step) => step.resource!);
  const ctorCalls = native.constructor_boundaries.filter((step: NativeStep) => step.event === "new_utxo");
  assert.equal(ctorCalls.length, 3);

  const entryCall = root[0];
  assert.deepEqual(entryCall.arguments, unit);
  const expectedExecution: NativeStep[] = [
    { event: "begin_execution", script: entryCall.method, arguments: unit },
    entryCall,
  ];
  for (const [slot, initial] of [10, 20, 30].entries()) {
    const argumentsRoot = [initial, 0, 0, 0];
    assert.deepEqual(native.constructor_boundaries.slice(2 * slot, 2 * slot + 2), [
      { event: "new_utxo", constructor: native.constructor, arguments: argumentsRoot },
      { event: "enter_constructor", constructor: native.constructor, arguments: argumentsRoot },
    ]);
    expectedExecution.push(
      { event: "new_utxo", constructor: native.constructor, arguments: argumentsRoot },
      { event: "enter_constructor", constructor: native.constructor, arguments: argumentsRoot },
      ...methods.map((method) => ({ event: "register_method", method: native.method_names[method] })),
      { event: "return", result: unit },
      receives[slot],
    );
  }

  const plans = [[2, "increment"], [0, "increment"], [1, "finish"]] as const;
  for (const [slot, name] of plans) {
    const method = native.method_names[name];
    expectedExecution.push(
      { event: "call_method", resource: receives[slot].resource, method, arguments: unit },
      { event: "enter_call", method, arguments: unit },
    );
    if (name === "finish") expectedExecution.push({ event: "yield_begin" });
    expectedExecution.push({ event: "return", result: unit }, { event: "receive_call_result", result: unit });
  }
  expectedExecution.push({ event: "return", result: unit });
  assert.deepEqual(native.execution, expectedExecution);
  assert.deepEqual(native.steps.slice(0, native.execution.length), native.execution);

  const expectedOutputs = [0, 2].map((slot) => {
    const step = native.histories[slot + 1].at(-1);
    assert.equal(step?.event, "get_storage");
    assert.ok(step?.storage);
    return {
      utxo: slot,
      storage: step.storage,
      methods: methods.map((method) => native.method_names[method]),
    };
  });
  assert.notDeepEqual(expectedOutputs[0].storage, expectedOutputs[1].storage);
  assert.ok(!native.histories[2].some((step: NativeStep) => step.event === "get_storage"));
  assert.deepEqual(native.statement, {
    entry: { script: entryCall.method, arguments: unit },
    inputs: [],
    input_tokens: [],
    output_tokens: [],
    signers: [],
    outputs: expectedOutputs,
  });
  const expectedSuffix = [
    ...expectedOutputs.flatMap((output, index) => [
      ...(index === 1 ? [{ event: "skip_consumed" }] : []),
      { event: "get_storage", storage: output.storage },
      ...output.methods.map((method) => ({ event: "read_abi", method })),
    ]),
    { event: "finalize_coordinator" },
    { event: "finish_transaction" },
  ];
  const suffix = native.steps.slice(native.execution.length);
  assert.deepEqual(suffix, expectedSuffix);

  const names = (selectors: Word[]) => selectors.map((selector) => {
    const match = methods.find((name) =>
      JSON.stringify(native.method_names[name]) === JSON.stringify(selector));
    assert.ok(match, "unknown native method selector");
    return match;
  });
  const survivors = native.statement.outputs.map((output, index) => {
    const field = native.storage[index].find((value) => value.name === "count");
    assert.ok(field);
    assert.equal(field.carrier, "s64");
    return { slot: output.utxo, count: field.value, methods: names(output.methods) };
  });
  assert.equal(native.storage.length, survivors.length);
  const allocation = ctorCalls.map((step, slot) => ({
    slot,
    initial: step.arguments![0],
  }));
  const calls = root.filter((step: NativeStep) => step.event === "call_method").map((step: NativeStep) => ({
    slot: slotFor(step.resource!),
    method: names([step.method!])[0],
  }));
  const consumed = allocation
    .filter((item) => !survivors.some((output) => output.slot === item.slot))
    .map((item) => item.slot);

  return {
    shared: { allocation, calls, consumed, survivors },
    finalization: { suffix, statement: native.statement, getter_records: native.storage },
  };
}

const declared = (kind: string, name: string) => ({ Declared: { kind, module: entry, name } });

export function guestFacts(execution: GuestCapture) {
  assert.equal(execution.class, "finished");
  const { guest, guest_outcome: { Returned: returned } } = execution.cells;
  assert.equal(returned.ty, "Unit");
  assert.equal(returned.value, "Unit");
  assert.equal(execution.cells.outcome, "completed");
  const events = guest.trace.instance_events;
  const root = { Coordinator: { id: 0, declaration: declared("Coordinator", "example") } };
  assert.deepEqual(events[0].Enter?.process, root);
  assert.deepEqual(events.at(-1)?.Return, { process: root, ty: "Unit", value: "Unit" });
  const creates = events.flatMap((event) => event.Create ? [event.Create] : []);
  assert.equal(creates.length, 3);
  const slotFor = allocs(creates, (create) => create.handle);
  const allocation = creates.map((create) => {
    assert.deepEqual(create.constructor, declared("Constructor", "CounterUtxo::new"));
    assert.deepEqual(create.caller, root);
    assert.equal(create.arguments.length, 1);
    return { slot: slotFor(create.handle), initial: create.arguments[0] };
  });

  const calls = events.flatMap((event, index) => {
    if (!event.Call) return [];
    const call = event.Call;
    assert.deepEqual(call.caller, root);
    const target = utxoMethodTarget(call.target);
    assert.ok(target);
    assert.deepEqual(target.owner, declared("Utxo", "CounterUtxo"));
    if (target.abi) assert.deepEqual(target.abi, declared("Abi", "Counter"));
    const method = methods.find((name) => target.name === name);
    assert.ok(method);
    assert.deepEqual(call.arguments, []);
    assert.deepEqual(events[index + 1].Enter, { process: call.callee, target: call.target, arguments: [] });
    const transition = events[index + 2];
    if (method === "finish") assert.deepEqual(transition.Retire, { handle: call.callee.Utxo.id });
    assert.deepEqual(events[index + 3].Return, { process: call.callee, ty: "Unit", value: "Unit" });
    assert.deepEqual(events[index + 4].Receive, { caller: root, callee: call.callee, ty: "Unit", value: "Unit" });
    return [{ slot: slotFor(call.callee.Utxo.id), method }];
  });
  const consumed = events.flatMap((event) => event.Retire ? [slotFor(event.Retire.handle)] : []);
  const survivors = creates.flatMap((create) => {
    const slot = slotFor(create.handle);
    const resource = returned.resources[create.handle];
    const declaration = declared("Utxo", "CounterUtxo");
    if (consumed.includes(slot)) {
      assert.deepEqual(resource, { Retired: { resource: declaration } });
      return [];
    }
    assert.ok("Live" in resource);
    assert.deepEqual(resource.Live.resource, declaration);
    const suspended = events.find((event) => event.Suspend?.handle === create.handle)?.Suspend;
    assert.ok(suspended);
    assert.deepEqual(resource.Live.methods, suspended.methods);
    assert.equal(resource.Live.point, suspended.point);
    const active = [];
    let cursor = resource.Live.methods;
    while (cursor !== "End") {
      active.push(cursor.Method.name);
      cursor = cursor.Method.rest;
    }
    return [{ slot, count: resource.Live.storage.count, methods: active }];
  });
  assert.equal(Object.keys(returned.resources).length, creates.length);
  return { allocation, calls, consumed, survivors };
}

