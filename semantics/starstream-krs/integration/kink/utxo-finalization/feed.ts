import assert from "node:assert/strict";
import type { Checkpoint } from "../handoffs/guest-transaction";
import { utxoMethodTarget, type Capabilities, type Declaration, type InstanceEvent, type ReplayEncoding, type Root, type Step } from "../handoffs/interleave";

type Resource = { Live: Checkpoint } | { Retired: { resource: Declaration } };
type Trace = Step[];
type Utxo = {
  trace: Trace;
  constructor: Declaration;
  fields: Map<string, unknown>;
  methods?: Capabilities;
  alias?: number;
  retired: boolean;
};

const key = (identity: readonly (number | bigint)[]) => identity.join(",");
const unit: Root = [0, 0, 0, 0];

// Translate the constructor, method and retirement boundaries in this fixture
// to the process-local history accepted by the transaction scheduler.
export function feedFreshUtxos(
  events: readonly InstanceEvent[],
  resources: Record<string, Resource>,
  encoding: ReplayEncoding,
  encodeMethods: (resource: Declaration, capabilities: Capabilities, encoding: ReplayEncoding) => ReturnType<ReplayEncoding["capability"]>[],
  executionOnly = false,
) {
  const root: Trace = [];
  const utxos = new Map<number, Utxo>();
  const snapshots = new Map<string, Record<string, unknown>>();
  const methodNames = new Map<string, string>();
  let nextAlias = 1;

  function utxo(id: number) {
    const instance = utxos.get(id);
    assert.ok(instance, `Missing allocation for handle ${id}`);
    return instance;
  }

  for (const event of events) {
    if ("Create" in event) {
      const { caller, handle, constructor, arguments: args } = event.Create;
      assert.ok("Coordinator" in caller && caller.Coordinator.id === 0);
      assert.ok(!utxos.has(handle));
      root.push({ event: "new_utxo", constructor: encoding.target(constructor), arguments: encoding.arguments(constructor, args) });
      utxos.set(handle, { trace: [], constructor, fields: new Map(), retired: false });
    } else if ("Enter" in event) {
      const { process, target, arguments: args } = event.Enter;
      const identity = encoding.target(target);
      const argumentsRoot = encoding.arguments(target, args);
      if ("Coordinator" in process) {
        assert.equal(process.Coordinator.id, 0);
        root.push({ event: "enter_call", method: identity, arguments: argumentsRoot });
      } else {
        assert.ok("Utxo" in process);
        const instance = utxo(process.Utxo.id);
        if (instance.alias === undefined) {
          assert.deepEqual(target, instance.constructor);
          instance.trace.push({ event: "enter_constructor", constructor: identity, arguments: argumentsRoot });
        } else {
          const method = utxoMethodTarget(target);
          assert.ok(method);
          const resource = resources[process.Utxo.id];
          assert.ok(resource);
          assert.deepEqual(method.owner, ("Live" in resource ? resource.Live : resource.Retired).resource);
          instance.trace.push({ event: "enter_call", method: identity, arguments: argumentsRoot });
        }
      }
    } else if ("Write" in event) {
      const { handle, field, value } = event.Write;
      utxo(handle).fields.set(field, value);
    } else if ("Suspend" in event) {
      const { handle, methods } = event.Suspend;
      const instance = utxo(handle);
      assert.equal(instance.methods, undefined, "This feed handles initial registration followed by ordinary calls or retirement");
      const resource = resources[handle];
      assert.ok(resource);
      const declaration = "Live" in resource ? resource.Live.resource : resource.Retired.resource;
      instance.methods = methods;
      const selectors = encodeMethods(declaration, methods, encoding);
      let available = methods;
      for (const selector of selectors) {
        assert.ok(available !== "End");
        methodNames.set(key(selector), available.Method.name);
        available = available.Method.rest;
        instance.trace.push({ event: "register_method", method: selector });
      }
      assert.equal(available, "End");
      instance.trace.push({ event: "return", result: unit });
    } else if ("Receive" in event) {
      const { caller, callee, ty, value } = event.Receive;
      assert.ok("Coordinator" in caller && caller.Coordinator.id === 0 && "Utxo" in callee);
      const { id } = callee.Utxo;
      const instance = utxo(id);
      if (instance.alias === undefined) {
        assert.ok(instance.methods !== undefined);
        const resource = resources[id];
        const declaration = "Live" in resource ? resource.Live.resource : resource.Retired.resource;
        assert.deepEqual(value, { Handle: { id, resource: declaration } });
        instance.alias = nextAlias++;
        root.push({ event: "receive_new_resource_handle", resource: instance.alias });
      } else {
        root.push({ event: "receive_call_result", result: encoding.result(ty, value) });
      }
    } else if ("Call" in event) {
      const { caller, callee, target, arguments: args } = event.Call;
      assert.ok("Coordinator" in caller && caller.Coordinator.id === 0 && "Utxo" in callee);
      const instance = utxo(callee.Utxo.id);
      assert.notEqual(instance.alias, undefined);
      assert.equal(instance.retired, false);
      root.push({
        event: "call_method", resource: instance.alias!, method: encoding.target(target),
        arguments: encoding.arguments(target, args),
      });
    } else if ("Retire" in event) {
      const instance = utxo(event.Retire.handle);
      assert.equal(instance.retired, false);
      instance.retired = true;
      instance.trace.push({ event: "yield_begin" });
    } else if ("Return" in event) {
      const { process, ty, value } = event.Return;
      assert.ok("Coordinator" in process || "Utxo" in process);
      const trace = "Utxo" in process ? utxo(process.Utxo.id).trace : root;
      trace.push({ event: "return", result: encoding.result(ty, value) });
    } else {
      throw new Error(`Out-of-scope guest observation ${Object.keys(event).join(", ")}`);
    }
  }

  assert.equal(utxos.size, Object.keys(resources).length);
  for (const [id, instance] of utxos) {
    assert.notEqual(instance.alias, undefined);
    const resource = resources[id];
    if (instance.retired) {
      assert.ok("Retired" in resource);
      continue;
    }
    assert.ok("Live" in resource);
    const checkpoint = resource.Live;
    assert.deepEqual(Object.fromEntries(instance.fields), checkpoint.storage);
    assert.deepEqual(instance.methods, checkpoint.methods);
    if (!executionOnly) {
      const storage = encoding.storage(checkpoint.resource, instance.fields);
      instance.trace.push({ event: "get_storage", storage });
      snapshots.set(key(storage), checkpoint.storage);
    }
  }

  const instances = [root, ...[...utxos.values()].map(({ trace }) => trace)];
  return {
    projection: { instances, input_methods: [] },
    method: (selector: readonly number[]) => {
      const name = methodNames.get(key(selector));
      assert.ok(name);
      return name;
    },
    storage: (storage: readonly (number | bigint)[]) => {
      const fields = snapshots.get(key(storage));
      assert.ok(fields);
      return fields;
    },
  };
}
