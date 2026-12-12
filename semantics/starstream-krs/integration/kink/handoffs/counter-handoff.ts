import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { checkpointOf, logicalReplayEncoding } from "./guest-transaction";
import { projectInstanceObservations, runInterleaver, type ReplayEncoding, type Root, type Step } from "./interleave";
import { captureGuest, type Input } from "./observe-krs-transaction";
import { captureNativeTransaction } from "./observe-native-transaction";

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

// Only the native backend knows the artifact-specific script identities and
// storage roots. Bind them by declaration and input lineage, after checking
// the concrete counts. Never substitute a native call argument or result.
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
      assert.ok(index >= 0);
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
      return phase === "load" ? statement.inputs[index].storage : statement.outputs[output].storage;
    },
  };
  const projected = projectInstanceObservations(guest.trace.instance_events, encoding);
  assert.ok(!("unavailable" in projected));
  assert.deepEqual(projected.instances, trace.instances, "per-instance trace mismatch");
  assert.deepEqual(projected.input_methods, statement.inputs.map(input => input.methods));
  assert.deepEqual(projected.required_signers, statement.signers);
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
