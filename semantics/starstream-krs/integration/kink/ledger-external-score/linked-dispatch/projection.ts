import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { utxoMethodTarget, type CallTarget, type Root, type Step } from "../../handoffs/interleave";
import type { dispatch } from "./probe-validated-link";
import type { Member } from "./rebind-score";

export type NativeCapture = {
  consumer_digest: string;
  input_count: number;
  output_count: number;
  output_digest: string;
  output_instance: string;
  output_storage: string;
  consumer_members: Record<string, Member>;
  trace: Step[][];
};
type Guest = Extract<Awaited<ReturnType<typeof dispatch>>, { checkpoint: unknown }>;

const hash = (name: string) => {
  const bytes = Buffer.from(new Bun.CryptoHasher("sha256").update(name.replaceAll("-", "_")).digest());
  return Array.from({ length: 8 }, (_, index) => bytes.readUInt32LE(index * 4)).join(",");
};

function nativeStorage(hex: string) {
  const bytes = Buffer.from(hex, "hex");
  let offset = 0;
  const fields = [32, 64, 64, 32, 32].map(width => {
    let value = 0n;
    let shift = 0n;
    let current;
    do {
      ok(offset < bytes.length && shift < BigInt(width));
      current = bytes[offset++];
      value |= BigInt(current & 127) << shift;
      shift += 7n;
    } while (current & 128);
    if (current & 64) value -= 1n << shift;
    strictEqual(BigInt.asIntN(width, value), value);
    return Number(value);
  });
  strictEqual(offset, bytes.length);
  const [point, chips, mult] = fields;
  return { point, chips, mult };
}

export function projectNative(native: NativeCapture) {
  const prefix = "[method]utxo.";
  const methods = new Map(Object.keys(native.consumer_members).filter(name => name.startsWith(prefix))
    .map(member => member.slice(prefix.length)).map(name => [hash(name), name]));
  const methodName = (selector: readonly number[]) => {
    const name = methods.get(selector.join(","));
    ok(name, "Unknown native method selector");
    return name;
  };
  const argument = ([value, ...rest]: Root) => {
    deepStrictEqual(rest, [0, 0, 0]);
    return value;
  };

  strictEqual(native.trace.length, 2);
  const [root, provider] = native.trace;
  const [entry, construct, alias] = root;
  const [start] = provider;
  ok(entry?.event === "enter_call" && construct?.event === "new_utxo" &&
    alias?.event === "receive_new_resource_handle" && start?.event === "enter_constructor");
  deepStrictEqual(construct.constructor, start.constructor);
  deepStrictEqual(entry.arguments, [0, 0, 0, 0]);
  deepStrictEqual(construct.arguments, [0, 0, 0, 0]);
  const caller = root.flatMap(step => {
    if (step.event !== "call_method") return [];
    strictEqual(step.resource, alias.resource);
    return [[methodName(step.method), argument(step.arguments)]];
  });
  const receiver = provider.flatMap(step => step.event === "enter_call"
    ? [[methodName(step.method), argument(step.arguments)]] : []);
  deepStrictEqual(caller, receiver);
  strictEqual(root.filter(step => step.event === "receive_call_result").length, caller.length);
  strictEqual(provider.filter(step => step.event === "return").length, receiver.length + 1);
  strictEqual(root.at(-1)?.event, "return");
  strictEqual(provider.at(-1)?.event, "get_storage");
  const registered = provider.flatMap(step => step.event === "register_method" ? [methodName(step.method)] : []);

  return {
    input_count: native.input_count,
    output_count: native.output_count,
    output: { contract: native.output_digest, instance: native.output_instance, ...nativeStorage(native.output_storage) },
    histories: { caller, receiver, registered },
  };
}

export function projectGuest({ checkpoint, events, output, consumer_digest }: Guest) {
  const { Declared: resource } = checkpoint.resource;
  const trace = events.instance_events;
  const [entry, construct, ...methods] = trace.flatMap(event => "Enter" in event ? [event.Enter] : []);
  deepStrictEqual(entry?.target, { Declared: { kind: "Coordinator", module: "consumer-" + consumer_digest + ".star", name: "example" } });
  deepStrictEqual(entry.arguments, []);
  const [allocation, ...returns] = trace.flatMap(event => "Receive" in event && "Utxo" in event.Receive.callee
    ? [{ handle: event.Receive.callee.Utxo.id, value: event.Receive.value, caller: event.Receive.caller }] : []);
  ok(allocation && construct && "Utxo" in construct.process && "Declared" in construct.target);
  const { handle } = allocation;
  deepStrictEqual(allocation.value, { Handle: { id: handle, resource: checkpoint.resource } });
  deepStrictEqual(allocation.caller, entry.process);
  strictEqual(construct.process.Utxo.id, handle);
  strictEqual(construct.target.Declared.module, resource.module);
  strictEqual(construct.target.Declared.kind, "Constructor");
  deepStrictEqual(construct.arguments, []);
  const nameOf = (name: string) => name.replaceAll("_", "-");
  function memberName(target: CallTarget) {
    const method = utxoMethodTarget(target);
    ok(method);
    deepStrictEqual(method.owner, checkpoint.resource);
    if (method.abi) deepStrictEqual(method.abi, { Declared: { module: resource.module, kind: "Abi", name: "Score" } });
    return nameOf(method.name);
  }
  const receiver = methods.map(({ target, arguments: args, process }) => {
    ok("Utxo" in process);
    strictEqual(process.Utxo.id, handle);
    strictEqual(args.length, 1);
    return [memberName(target), args[0]];
  });
  const caller = trace.flatMap(event => {
    if (!("Call" in event)) return [];
    const { caller, callee, target, arguments: args } = event.Call;
    deepStrictEqual(caller, entry.process);
    ok("Utxo" in callee);
    strictEqual(callee.Utxo.id, handle);
    strictEqual(args.length, 1);
    return [[memberName(target), args[0]]];
  });
  strictEqual(returns.length, caller.length);
  for (const result of returns) {
    strictEqual(result.handle, handle);
    strictEqual(result.value, "Unit");
    deepStrictEqual(result.caller, entry.process);
  }
  const registered: string[] = [];
  for (let current = checkpoint.methods; current !== "End"; current = current.Method.rest) {
    registered.push(nameOf(current.Method.name));
  }
  const [{ Snapshot: snapshot }] = output.outputs;
  strictEqual(snapshot.input, "New");
  const { chips, mult } = checkpoint.storage;
  deepStrictEqual(checkpoint.storage, { chips, mult });
  ok(typeof chips === "number" && typeof mult === "number");
  return {
    input_count: output.inputs.length,
    output_count: output.outputs.length,
    output: { contract: snapshot.contract.$hex, instance: snapshot.instance, point: checkpoint.point, chips, mult },
    histories: { caller, receiver, registered },
  };
}
