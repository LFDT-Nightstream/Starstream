import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { checkpointOf, logicalReplayEncoding } from "./guest-transaction";
import { stringifyInterleaverJson, parseInterleaverJson, projectInstanceObservations, runInterleaver, type ReplayEncoding, type Root, type Step } from "./interleave";
import { captureGuest, ledgerMethodWords, type Input } from "./observe-krs-transaction";
import { captureNativeTransaction, counterRoot } from "./observe-native-transaction";

type Guest = Extract<Awaited<ReturnType<typeof captureGuest>>, { kind: "returned" }>;
type Native = ReturnType<typeof captureNativeTransaction>["cells"];
type Method = ReturnType<ReplayEncoding["target"]>;
type Storage = { methods: Method[]; storage: Root };
export type CounterStatement = {
  entry: { script: Method; resource_ids: number[]; arguments: Root };
  inputs: Storage[];
  outputs: (Storage & { utxo: number })[];
  signers: number[];
  input_tokens: never[];
  output_tokens: never[];
};

export function fixture(name: string): Input {
  const flow = Bun.TOML.parse(readFileSync(join(import.meta.dir, "FLOW.toml"), "utf8"));
  const program = flow.program.find((row: { id: string }) => row.id === "transaction/" + name);
  assert.ok(program, name);
  return JSON.parse(JSON.stringify(program.inputs, (_, value) => value?.$file
    ? { $hex: readFileSync(resolve(import.meta.dir, "../../../../..", value.$file)).toString("hex") }
    : value));
}

function scalar(value: unknown): Root {
  if (value === "Unit") return [0, 0, 0, 0];
  assert.ok(typeof value === "number" && Number.isSafeInteger(value));
  const bits = BigInt.asUintN(64, BigInt(value));
  return [Number(bits & 0xffffffffn), Number(bits >> 32n), 0, 0];
}

// Fixture-specific mapping from the guest checkpoint to the native storage
// record. Recompute its commitment without reading either native trace root.
function storageRoot(snapshot: Guest["transaction"]["outputs"][number], expected: Root): Root {
  const image = checkpointOf(snapshot);
  assert.deepEqual(image.resource, { Declared: { module: "root.star", kind: "Utxo", name: "Counter" } });
  assert.equal(image.point, 1);
  assert.deepEqual(image.locals, {});
  assert.deepEqual(Object.keys(image.storage), ["count"]);
  assert.equal(image.arguments.length, 1);
  const count = image.storage.count;
  const initial = image.arguments[0];
  assert.ok(typeof count === "number" && Number.isSafeInteger(count));
  assert.ok(typeof initial === "number" && Number.isSafeInteger(initial));
  const derived = counterRoot(count, initial);
  assert.deepEqual(derived, expected, "Counter storage commitment mismatch");
  return derived;
}

export function bindCounters(guest: Guest, native: Native) {
  const { trace, guest: result, loaded_inputs } = native;
  assert.ok(trace.outcome === "captured" && result.outcome === "returned");
  const statement = trace.statement as CounterStatement;
  assert.deepEqual(statement.input_tokens, []);
  assert.deepEqual(statement.output_tokens, []);
  assert.equal(loaded_inputs.length, 2);
  assert.equal(guest.bindings.length, loaded_inputs.length);
  assert.deepEqual(guest.transaction.inputs.map(ref => ref.Genesis.index), result.inputs.map(ref => ref.index));
  assert.deepEqual(guest.transaction.events.map(({ Event }) => [Event.abi, Event.name, Event.payload.$hex]),
    result.application_events.map(event => [event.abi_name, event.name, event.params]));
  assert.equal(result.outputs.length, guest.transaction.outputs.length);
  assert.equal(result.outputs.length, statement.outputs.length);
  const contract = guest.stock[0].Snapshot.contract;
  for (const [i, loaded] of loaded_inputs.entries()) {
    assert.deepEqual(loaded.contract, loaded_inputs[0].contract);
    assert.equal(loaded.reference.transaction, null);
    assert.equal(loaded.reference.index, i);
    assert.deepEqual(guest.bindings[i].Hydrated.snapshot.Snapshot.contract, contract);
  }
  for (const [i, output] of result.outputs.entries()) {
    const snapshot = guest.transaction.outputs[i].Snapshot;
    assert.deepEqual(output.contract, loaded_inputs[0].contract);
    assert.deepEqual(snapshot.contract, contract);
    assert.equal(output.instance, snapshot.instance);
    assert.equal(stringifyInterleaverJson(output.methods), JSON.stringify(ledgerMethodWords(snapshot.methods)));
  }
  const imported = trace.instances[trace.coordinator_processes[1]][0] as Step;
  assert.equal(imported.event, "enter_call");
  const logical = logicalReplayEncoding();
  const encoding: ReplayEncoding = {
    ...logical,
    target(target) {
      if ("UtxoAbiMethod" in target) {
        assert.equal(target.UtxoAbiMethod.abi.Declared.name, "CounterApi");
        assert.equal(target.UtxoAbiMethod.owner.Declared.name, "Counter");
        return logical.target(target);
      }
      const { kind, module, name } = target.Declared;
      if (kind === "Constructor") {
        assert.equal(module, "root.star");
        assert.equal(name, "Counter::new");
        const step = (trace.instances[0] as Step[]).find(step => step.event === "new_utxo");
        assert.ok(step?.event === "new_utxo");
        return step.constructor;
      }
      assert.equal(kind, "Coordinator");
      if (module === "root.star" && name === "run") return statement.entry.script;
      assert.equal(module, "callee.star");
      assert.equal(name, "work");
      return imported.method;
    },
    arguments(_, values) {
      assert.ok(values.length <= 1);
      return scalar(values.length ? values[0] : "Unit");
    },
    result: (_, value) => scalar(value),
    storage(resource, fields, handle, phase) {
      assert.equal(resource.Declared.name, "Counter");
      const index = guest.bindings.findIndex(({ Hydrated }) => Hydrated.handle === handle);
      if (index < 0) {
        assert.equal(phase, "output");
        assert.equal(result.outputs.length, 1);
        assert.equal(result.outputs[0].input, null);
        assert.equal(guest.transaction.outputs[0].Snapshot.input, "New");
        assert.equal(statement.outputs[0].utxo, loaded_inputs.length);
        assert.equal(checkpointOf(guest.transaction.outputs[0]).storage.count, fields.get("count"));
        assert.equal(BigInt(fields.get("count") as number), BigInt(result.outputs[0].count));
        return storageRoot(guest.transaction.outputs[0], statement.outputs[0].storage);
      }
      assert.equal(guest.bindings[index].Hydrated.reference.Genesis.index, loaded_inputs[index].reference.index);
      const output = result.outputs.findIndex(item => item.input === index);
      if (phase === "output") {
        assert.ok(output >= 0, "wrong surviving input");
        const snapshot = guest.transaction.outputs[output];
        assert.deepEqual(snapshot.Snapshot.input, { Continued: { index } });
        assert.equal(checkpointOf(snapshot).storage.count, fields.get("count"));
        assert.equal(statement.outputs[output].utxo, index);
      }
      const count = phase === "load" ? loaded_inputs[index].count : result.outputs[output].count;
      assert.equal(BigInt(fields.get("count") as number), BigInt(count));
      return phase === "load"
        ? storageRoot(guest.bindings[index].Hydrated.snapshot, statement.inputs[index].storage)
        : storageRoot(guest.transaction.outputs[output], statement.outputs[output].storage);
    },
  };
  const projected = projectInstanceObservations(guest.trace.instance_events, encoding);
  assert.ok(!("unavailable" in projected));
  assert.deepEqual(parseInterleaverJson(stringifyInterleaverJson(projected.instances)), trace.instances, "per-instance trace mismatch");
  assert.deepEqual(projected.input_methods, statement.inputs.map(input => input.methods));
  assert.deepEqual(projected.required_signers, statement.signers.map(BigInt));
  return projected;
}

export function scheduleCounters(guest: Guest, native: Native) {
  const projected = bindCounters(guest, native);
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const schedule = runInterleaver(oracle, projected, true);
  const { trace } = native;
  assert.ok(trace.outcome === "captured");
  assert.deepEqual(schedule.statement, trace.statement);
  assert.deepEqual(schedule.steps, trace.steps);
  assert.deepEqual(schedule.coordinators, trace.coordinator_processes);
  assert.deepEqual(schedule.utxos, trace.utxo_processes);
  assert.deepEqual(schedule.tokens, trace.token_processes);
  assert.equal(schedule.replay.outcome, "verified", schedule.replay.reason);
  assert.equal(schedule.replay.removed_finalization_rejected, true);
  return { ...schedule, ...projected };
}
