import { isDeepStrictEqual } from "node:util";
import { componentExport, type Invocation } from "./fixtures";

type Scalar = "I64" | "Unit";
type Declaration = { Declared: { module: string; kind: string; name: string } };
type Coordinator = { Coordinator: { id: number; declaration: Declaration } };
type Effect = { Abi: { abi: string; name: string } };
type Call = { target: Declaration; arguments: unknown[]; caller: Coordinator; callee: Coordinator };
type Result = { ty: Scalar; value: unknown };
type InstanceEvent =
  | { Call: Call }
  | { Enter: { target: Declaration; arguments: unknown[]; process: Coordinator } }
  | { Return: Result & { process: Coordinator } }
  | { Receive: Result & { caller: Coordinator; callee: Coordinator } }
  | { RaiseEffect: { effect: Effect; arguments: unknown[]; process: Coordinator } }
  | { EnterEffect: { effect: Effect; arguments: unknown[]; process: Coordinator } }
  | { ReturnEffect: Result & { effect: Effect; process: Coordinator } }
  | { ResumeEffect: Result & { effect: Effect; process: Coordinator } }
  | { OpenEffectScope: { process: Coordinator } }
  | { CloseEffectScope: { process: Coordinator } };
type Script = { name: string; parameters: { Parameter: { ty: Scalar } }[]; result: Scalar };
type Module = { id: string; program: { Definitions: { definitions: { Script?: Script }[] } } };
export type CheckedGraph = { Modules: { modules: ({ Module: Module } | { Linked: Module })[] } };
export type GuestEnd = {
  class: string;
  reason?: string;
  cells: {
    outcome: string;
    guest_outcome: { Returned: Result };
    guest: { trace: { instance_events: InstanceEvent[] } };
  };
};
type ScriptTarget = { Script: { module: string; export: string } };
type Bytes = { $hex: string };
const zero: Bytes = { $hex: "0".repeat(64) };

function exactInteger(value: unknown): bigint {
  if (typeof value === "number" && Number.isSafeInteger(value)) return BigInt(value);
  const decimal = typeof value === "object" && value !== null && "$int" in value
    ? value.$int : JSON.isRawJSON(value) ? JSON.stringify(value) : undefined;
  if (typeof decimal !== "string" || !/^-?\d+$/.test(decimal)) {
    throw new Error(`Expected a precision-preserved i64, found ${JSON.stringify(value)}`);
  }
  return BigInt(decimal);
}

function valueRoot(ty: Scalar, value: unknown): Bytes {
  if (ty === "Unit" && value === "Unit") return zero;
  if (ty !== "I64") throw new Error("Expected a unit or signed i64 trace value");
  const integer = exactInteger(value);
  if (BigInt.asIntN(64, integer) !== integer) throw new Error("Trace value exceeds i64");
  const bits = BigInt.asUintN(64, integer);
  const words = Buffer.alloc(32);
  words.writeBigUInt64LE(bits & 0xffff_ffffn, 0);
  words.writeBigUInt64LE(bits >> 32n, 8);
  return { $hex: words.toString("hex") };
}

function effectIdentity({ Abi: { abi, name } }: Effect): Bytes {
  return { $hex: new Bun.CryptoHasher("sha256").update(`${abi}#${name}`).digest("hex") };
}

export function project(checked: CheckedGraph, action: Invocation, end: GuestEnd) {
  if (end.class !== "finished" || end.cells.outcome !== "completed" || end.cells.guest_outcome.Returned.ty !== "Unit") {
    throw new Error(`Expected a finished coordinator invocation (${end.reason ?? end.cells.outcome})`);
  }
  const modules = new Map(checked.Modules.modules.map((module) => {
    const view = "Module" in module ? module.Module : module.Linked;
    return [view.id, view];
  }));

  function script({ Declared: { module, kind, name } }: Declaration) {
    const declaration = modules.get(module)?.program.Definitions.definitions.find(({ Script }) =>
      Script?.name === name)?.Script;
    if (kind !== "Coordinator" || !declaration) throw new Error(`Unknown checked coordinator ${module}::${name}`);
    const target = { Script: { module, export: componentExport(name) } } satisfies ScriptTarget;
    return { target, declaration };
  }

  function argumentsOf(declaration: Script, values: unknown[]) {
    const types = declaration.parameters.map(({ Parameter }) => Parameter.ty);
    if (!types.length && !values.length) return zero;
    if (types.length === 1 && values.length === 1 && types[0] === "I64") return valueRoot(types[0], values[0]);
    throw new Error("Expected an empty or single-i64 coordinator argument list");
  }

  const history: unknown[] = [];
  const instances = new Map<number, { declaration: Declaration; events: unknown[]; returned?: Result }>();
  const pending = new Map<number, Call>();
  const record = ({ Coordinator: { id, declaration } }: Coordinator, event: unknown) => {
    const instance = instances.get(id);
    if (!instance || !isDeepStrictEqual(instance.declaration, declaration)) throw new Error(`Unknown process ${id}`);
    instance.events.push(event);
    history.push(event);
  };

  for (const event of end.cells.guest.trace.instance_events) {
    if ("Enter" in event) {
      const { process, target, arguments: values } = event.Enter;
      const { id, declaration } = process.Coordinator;
      const { declaration: resolved, target: exportId } = script(target);
      if (instances.has(id) || !isDeepStrictEqual(target, declaration)) throw new Error("Unexpected coordinator entry");
      if (!instances.size) {
        if (exportId.Script.module !== action.entry || exportId.Script.export !== componentExport(action.name) ||
            !isDeepStrictEqual(values, action.arguments)) throw new Error("Guest root entry differs from the invocation");
      } else {
        const call = pending.get(id);
        if (!call || !isDeepStrictEqual(call.callee, process) ||
            !isDeepStrictEqual(call.arguments, values)) throw new Error("Guest entry differs from its caller's arguments");
      }
      instances.set(id, { declaration, events: [] });
      record(process, { Enter: { target: exportId, value: argumentsOf(resolved, values) } });
    } else if ("Call" in event) {
      const call = event.Call;
      const { id, declaration } = call.callee.Coordinator;
      if (instances.has(id) || pending.has(id) || !isDeepStrictEqual(declaration, call.target)) {
        throw new Error("Coordinator call did not allocate a fresh matching callee");
      }
      const { target, declaration: resolved } = script(call.target);
      pending.set(id, call);
      record(call.caller, { Call: { target, value: argumentsOf(resolved, call.arguments) } });
    } else if ("Return" in event) {
      const { process, ty, value } = event.Return;
      const instance = instances.get(process.Coordinator.id);
      if (!instance || instance.returned || script(instance.declaration).declaration.result !== ty) {
        throw new Error("Coordinator returned with an unexpected declared type or process");
      }
      instance.returned = { ty, value };
      record(process, { Return: { value: valueRoot(ty, value) } });
    } else if ("Receive" in event) {
      const { caller, callee, ty, value } = event.Receive;
      const { id } = callee.Coordinator;
      const call = pending.get(id);
      if (!call || !isDeepStrictEqual(call.caller, caller) || !isDeepStrictEqual(call.callee, callee) ||
          !isDeepStrictEqual(instances.get(id)?.returned, { ty, value })) {
        throw new Error("Coordinator received a result unrelated to its call");
      }
      pending.delete(id);
      record(caller, { Receive: { value: valueRoot(ty, value) } });
    } else if ("RaiseEffect" in event || "EnterEffect" in event) {
      const observed = "RaiseEffect" in event ? event.RaiseEffect : event.EnterEffect;
      const kind = "RaiseEffect" in event ? "RaiseEffect" : "EnterHandler";
      if (observed.arguments.length) throw new Error("Expected the coordinator fixture's unit effect");
      record(observed.process, { [kind]: { effect: effectIdentity(observed.effect), value: zero } });
    } else if ("ReturnEffect" in event) {
      const { process, ty, value } = event.ReturnEffect;
      if (ty !== "Unit") throw new Error("Expected a unit handler return");
      record(process, { ExitHandler: { handled: true, value: valueRoot(ty, value) } });
    } else if ("ResumeEffect" in event) {
      const { process, ty, value } = event.ResumeEffect;
      if (ty !== "Unit") throw new Error("Expected a unit effect resume");
      record(process, { ResumeEffect: { value: valueRoot(ty, value) } });
    } else if (!("OpenEffectScope" in event) && !("CloseEffectScope" in event)) {
      throw new Error(`Unexpected coordinator fixture event ${JSON.stringify(event)}`);
    }
  }
  if (!instances.size || pending.size || [...instances.values()].some(({ returned }) => !returned)) {
    throw new Error("Coordinator trace has an incomplete call");
  }
  const { ty, value } = end.cells.guest_outcome.Returned;
  if (!isDeepStrictEqual(instances.values().next().value?.returned, { ty, value })) {
    throw new Error("Root trace return differs from the guest outcome");
  }
  return { Run: {
    events: history,
    instances: [...instances.values()].map(({ events }) => ({ Instance: { events } })),
  } };
}
