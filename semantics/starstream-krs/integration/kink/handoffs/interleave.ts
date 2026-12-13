import { isDeepStrictEqual } from "node:util";

// Project an already checked guest execution into the interleaver's input.
// The embedding supplies artifact identities and encodes committed values.
export type Declaration = {
  Declared: { module: string; kind: string; name: string };
};
export type UtxoAbiMethodDeclaration = {
  UtxoAbiMethod: { owner: Declaration; abi: Declaration; name: string };
};
export type CallTarget = Declaration | UtxoAbiMethodDeclaration;

export function utxoMethodTarget(target: CallTarget) {
  if ("UtxoAbiMethod" in target) return target.UtxoAbiMethod;
  const { module, kind, name } = target.Declared;
  if (kind !== "Method") return undefined;
  const [resource, member, ...rest] = name.split("::");
  if (!resource || !member || rest.length) throw new Error(`Invalid UTXO method identity ${name}`);
  return { owner: { Declared: { module, kind: "Utxo", name: resource } }, name: member, abi: undefined };
}

type Callable = { Coordinator: { id: number; declaration: Declaration } } | { Utxo: { id: number } };
export type Receiver = Callable | { Token: { id: number } };
export type Capabilities = "End" | { Method: { name: string; rest: Capabilities } };
type Storage = Record<string, unknown>;
type Values = unknown[];
type HostRequest = {
  Call: {
    id: number;
    function: { Wit: { namespace: string; package: string; interface: string; name: string } };
    arguments: Values;
    result: unknown;
  };
};
type HostReply = { Result: { id: number; value: unknown } } | { Failed: { id: number; reason: string } };
export type InstanceEvent =
  | { Enter: { process: Receiver; target: CallTarget; arguments: Values } }
  | { Call: { caller: Receiver; callee: Callable; target: CallTarget; arguments: Values } }
  | { Return: { process: Receiver; ty: unknown; value: unknown } }
  | { Receive: { caller: Receiver; callee: Receiver; ty: unknown; value: unknown } }
  | { Trap: { process: Receiver; kind: string } }
  | { HostRequested: { process: Receiver; request: HostRequest } }
  | { HostReplied: { process: Receiver; reply: HostReply } }
  | { Load: { handle: number; resource: Declaration; storage: Storage; methods: Capabilities } }
  | { Create: { caller: Receiver; handle: number; constructor: Declaration; arguments: Values } }
  | { Write: { handle: number; field: string; value: unknown } }
  | { Suspend: { handle: number; methods: Capabilities } }
  | { Retire: { handle: number } }
  | { DeclaredTokenLoaded: { id: number; index: number; declaration: Declaration; storage: Storage; owner: "Detached" | { Attached: { utxo: number } } } }
  | { TokenMintStarted: { process: Receiver; id: number; index: number; constructor: Declaration; arguments: Values } }
  | { TokenWrite: { id: number; field: string; value: unknown } }
  | { TokenCallbackEntered: { caller: Receiver; id: number; index: number; operation: "Attach" | "Detach"; utxo: number } }
  | { TokenAttached: { process: Receiver; id: number; index: number; destination: number } }
  | { TokenDetached: { process: Receiver; id: number; index: number; source: number } };

type Identity = readonly [number, number, number, number, number, number, number, number];
type Word = number | bigint;
export type Root = readonly [Word, Word, Word, Word];
type ResourceArguments = { kinds: number; handles: [number, number, number, number] };
const EMPTY_RESOURCES: ResourceArguments = { kinds: 0, handles: [0, 0, 0, 0] };

export type Step =
  | { event: "set_storage"; kind: "utxo"; storage: Root; entry_handle: number }
  | { event: "set_storage"; kind: { token: { interface: number } }; storage: Root; entry_handle: number }
  | { event: "enter_call"; resources: ResourceArguments; method: Identity; arguments: Root }
  | { event: "call_coordinator"; resources: ResourceArguments; script: Identity; arguments: Root }
  | { event: "call_method"; resource: number; method: Identity; arguments: Root }
  | { event: "assert_signed_by"; key: bigint }
  | { event: "return" | "receive_call_result"; result: Root }
  | { event: "yield_begin" }
  | { event: "register_method"; method: Identity }
  | { event: "get_storage"; storage: Root }
  | { event: "mint" | "new_utxo" | "enter_constructor"; constructor: Identity; arguments: Root }
  | { event: "enter_mint"; constructor: Identity; arguments: Root; interface: number }
  | { event: "receive_new_resource_handle"; resource: number }
  | { event: "attach"; token: number; destination: number }
  | { event: "enter_attach"; interface: number; destination: number }
  | { event: "get_token_storage"; interface: number; storage: Root };

export interface ReplayEncoding {
  target(declaration: CallTarget): Identity;
  capability(resource: Declaration, name: string): Identity;
  arguments(target: CallTarget, values: Values): Root;
  result(type: unknown, value: unknown): Root;
  storage(resource: Declaration, fields: ReadonlyMap<string, unknown>, handle: number, phase: "load" | "output"): Root;
}

type Resource = {
  declaration: Declaration;
  fields: Map<string, unknown>;
  steps: Step[];
  hasMethods: boolean;
};

// Current component method selectors encode a name without the ABI.
// Refuse collisions before the ledger set can silently merge two methods.
export function* wireMethodNames(available: Capabilities) {
  const seen = new Set<string>();
  while (available !== "End") {
    const { name, rest } = available.Method;
    if (seen.has(name)) throw new Error("Ambiguous component method selector " + name);
    seen.add(name);
    yield name;
    available = rest;
  }
}

export function methods(resource: Declaration, available: Capabilities, encoding: ReplayEncoding): Identity[] {
  return Array.from(wireMethodNames(available), name => encoding.capability(resource, name));
}

export function inputCapabilities(selectors: Identity[]): Identity[] {
  // The ledger stores a set of four u64 method words. Scope the sort and
  // deduplication to preloads so future registrations keep their sequence.
  const unique = new Map(selectors.map((selector) => [selector.join(","), selector]));
  return [...unique.values()].sort((left, right) => {
    for (let i = 0; i < left.length; i += 2) {
      const order = left[i + 1] - right[i + 1] || left[i] - right[i];
      if (order !== 0) return order;
    }
    return 0;
  });
}

export function terminalGuestTrap(events: readonly InstanceEvent[]) {
  return events.findLast((event): event is Extract<InstanceEvent, { Trap: unknown }> => "Trap" in event)?.Trap;
}

export class InterleaverRejection extends Error {
  constructor(readonly reason: string) {
    super(reason);
  }
}

function signerKey({ arguments: args, result }: HostRequest["Call"]): bigint {
  const [argument] = args;
  if (args.length !== 1 || result !== "Unit" || !argument || typeof argument !== "object" || !("Record" in argument)) {
    throw new Error("Expected one public-key record and a unit result for the ledger signer assertion");
  }
  const fields = (argument.Record as { fields?: unknown } | null)?.fields;
  if (!Array.isArray(fields) || fields.length !== 1) {
    throw new Error("Expected one field in the ledger public-key record");
  }
  const [value] = fields;
  let key: bigint | undefined;
  if (typeof value === "bigint") {
    key = value;
  } else if (typeof value === "number" && Number.isSafeInteger(value)) {
    key = BigInt(value);
  } else if (JSON.isRawJSON(value) && /^-?\d+$/.test(value.rawJSON)) {
    key = BigInt(value.rawJSON);
  } else if (value && typeof value === "object" && "$int" in value &&
      typeof value.$int === "string" && /^(0|[1-9]\d*)$/.test(value.$int)) {
    // KRS uses a tagged decimal for an Int beyond i64 at RuntimeValue.
    key = BigInt(value.$int);
  }
  if (key === undefined || key < 0n || key > 0xffff_ffff_ffff_ffffn) {
    throw new Error("Expected an exact u64 signer key");
  }
  return key;
}

export function observeSignerAssertions(events: readonly InstanceEvent[]) {
  const requests = new Set<number>();
  const pending = new Map<number, { process: Receiver; key: bigint }>();
  const answered = new Map<number, bigint>();

  for (const event of events) {
    if ("HostRequested" in event) {
      const { process, request: { Call } } = event.HostRequested;
      const { id, function: { Wit: target } } = Call;
      if (requests.has(id)) throw new Error(`Reused host request ID ${id}`);
      requests.add(id);
      if (target.namespace === "starstream" && target.package === "std" && target.interface === "ledger" &&
          target.name === "assert-transaction-signed-by") {
        pending.set(id, { process, key: signerKey(Call) });
      }
    } else if ("HostReplied" in event) {
      const { process, reply } = event.HostReplied;
      const id = "Result" in reply ? reply.Result.id : reply.Failed.id;
      if (!requests.has(id)) throw new Error(`Reply before host request ${id}`);
      if (answered.has(id)) throw new Error(`Repeated reply for ledger signer request ${id}`);
      const assertion = pending.get(id);
      if (assertion === undefined) continue;
      if (!isDeepStrictEqual(process, assertion.process) || !("Result" in reply) || reply.Result.value !== "Unit") {
        throw new Error(`Ledger signer request ${id} needs a successful unit reply from its process`);
      }
      pending.delete(id);
      answered.set(id, assertion.key);
    }
  }
  if (pending.size > 0) throw new Error("Missing reply for a ledger signer assertion");
  const required_signers = [...new Set(answered.values())].sort((left, right) => left < right ? -1 : left > right ? 1 : 0);
  return { answered, required_signers };
}

// Native call_arguments commits ordinary parameters separately from the
// caller-local resource handles. Preserve parameter order in both subsequences.
function coordinatorArguments(values: Values) {
  const ordinary: Values = [];
  let kinds = 0;
  const handles: [number, number, number, number] = [0, 0, 0, 0];
  let lane = 0;
  for (const value of values) {
    if (!value || typeof value !== "object" || !("Handle" in value || "TokenHandle" in value)) {
      ordinary.push(value);
      continue;
    }
    if ("Handle" in value && "TokenHandle" in value) throw new Error("Ambiguous coordinator resource");
    const kind = "Handle" in value ? 1 : 2;
    const resource = "Handle" in value ? value.Handle : value.TokenHandle;
    if (!resource || typeof resource !== "object" || !("id" in resource)) {
      throw new Error("Invalid coordinator resource argument");
    }
    const raw = resource.id;
    const id = typeof raw === "string" && /^\d+$/.test(raw) ? Number(raw) : raw;
    if (typeof id !== "number" || !Number.isInteger(id) || id < 0 || id > 0xffffffff) {
      throw new Error("Expected a u32 resource handle");
    }
    if (lane >= 4) throw new Error("More than four resource arguments in coordinator call");
    kinds |= kind << (lane * 2);
    handles[lane] = id;
    lane += 1;
  }
  return { ordinary, resources: { kinds, handles } };
}

export function projectInstanceObservations(
  events: readonly InstanceEvent[],
  encoding: ReplayEncoding,
): { required_signers: bigint[] } & ({ instances: Step[][]; input_methods: Identity[][] } | { unavailable: string }) {
  // Replay transactions end with a returned root. Trap details remain guest evidence.
  if (terminalGuestTrap(events)) return { unavailable: "guest trapped", required_signers: [] };
  // Resolve replies before placing assertions at their request positions.
  const { answered, required_signers } = observeSignerAssertions(events);

  const root: Step[] = [];
  const inputMethods: Identity[][] = [];
  const loaded = new Map<number, Resource>();
  const coordinators = new Map<number, Step[]>([[0, root]]);
  const newInstances: Step[][] = [];
  const created = new Set<number>();
  const constructing = new Map<number, Extract<InstanceEvent, { Create: unknown }>["Create"]>();

  function resource(handle: number) {
    const input = loaded.get(handle);
    if (!input) throw new Error(`Unknown UTXO handle ${handle}`);
    return input;
  }

  function trace(process: Receiver) {
    if ("Utxo" in process) return resource(process.Utxo.id).steps;
    if ("Token" in process) throw new Error("Token process outside the loaded-UTXO replay slice");
    const steps = coordinators.get(process.Coordinator.id);
    if (!steps) throw new Error(`Unknown coordinator instance ${process.Coordinator.id}`);
    return steps;
  }

  for (const event of events) {
    if ("Load" in event) {
      const { handle, resource: declaration, storage, methods: capabilities } = event.Load;
      if (loaded.has(handle)) throw new Error(`Duplicated hydrated UTXO handle ${handle}`);
      const fields = new Map(Object.entries(storage));
      const selectors = inputCapabilities(methods(declaration, capabilities, encoding));
      const steps: Step[] = [{
        event: "set_storage", kind: "utxo", storage: encoding.storage(declaration, fields, handle, "load"), entry_handle: handle,
      }];
      loaded.set(handle, { declaration, fields, steps, hasMethods: selectors.length > 0 });
      inputMethods.push(selectors);
    } else if ("Create" in event) {
      const { caller, handle, constructor, arguments: values } = event.Create;
      if (loaded.has(handle)) throw new Error("Reused constructor handle");
      const { module, kind, name } = constructor.Declared;
      const [owner, member, ...rest] = name.split("::");
      if (kind !== "Constructor" || !owner || !member || rest.length) throw new Error("Invalid constructor identity");
      trace(caller).push({ event: "new_utxo", constructor: encoding.target(constructor), arguments: encoding.arguments(constructor, values) });
      const steps: Step[] = [];
      newInstances.push(steps);
      created.add(handle);
      constructing.set(handle, event.Create);
      loaded.set(handle, { declaration: { Declared: { module, kind: "Utxo", name: owner } },
        fields: new Map(), steps, hasMethods: false });
    } else if ("Call" in event) {
      const { caller, callee, target, arguments: values } = event.Call;
      const method = encoding.target(target);
      if ("Coordinator" in callee) {
        const { ordinary, resources } = coordinatorArguments(values);
        const { id } = callee.Coordinator;
        if (coordinators.has(id)) throw new Error(`Reused coordinator instance ${id}`);
        const steps: Step[] = [];
        coordinators.set(id, steps);
        newInstances.push(steps);
        trace(caller).push({
          event: "call_coordinator", resources, script: method, arguments: encoding.arguments(target, ordinary),
        });
      } else {
        resource(callee.Utxo.id);
        trace(caller).push({ event: "call_method", resource: callee.Utxo.id, method, arguments: encoding.arguments(target, values) });
      }
    } else if ("Enter" in event) {
      const { process, target, arguments: values } = event.Enter;
      if ("Utxo" in process && constructing.has(process.Utxo.id)) {
        const creation = constructing.get(process.Utxo.id)!;
        if (trace(process).length || !isDeepStrictEqual(target, creation.constructor) ||
            !isDeepStrictEqual(values, creation.arguments)) throw new Error("Mismatched constructor entry");
        trace(process).push({ event: "enter_constructor", constructor: encoding.target(target), arguments: encoding.arguments(target, values) });
        continue;
      }
      const { ordinary, resources } = "Coordinator" in process
        ? coordinatorArguments(values)
        : { ordinary: values, resources: EMPTY_RESOURCES };
      trace(process).push({
        event: "enter_call",
        resources,
        method: encoding.target(target),
        arguments: encoding.arguments(target, ordinary),
      });
    } else if ("Return" in event) {
      const { process, ty, value } = event.Return;
      trace(process).push({ event: "return", result: encoding.result(ty, value) });
    } else if ("Receive" in event) {
      const { caller, callee, ty, value } = event.Receive;
      if ("Utxo" in callee && constructing.has(callee.Utxo.id)) {
        const handle = callee.Utxo.id;
        const input = resource(handle);
        if (!isDeepStrictEqual(constructing.get(handle)!.caller, caller) ||
            !isDeepStrictEqual(value, { Handle: { id: handle, resource: input.declaration } }) ||
            !isDeepStrictEqual(ty, { Resource: { declaration: input.declaration } }) ||
            input.steps.at(-1)?.event !== "return") throw new Error("Mismatched constructor result");
        constructing.delete(handle);
        trace(caller).push({ event: "receive_new_resource_handle", resource: handle });
        continue;
      }
      trace(caller).push({ event: "receive_call_result", result: encoding.result(ty, value) });
    } else if ("HostRequested" in event) {
      const { process, request: { Call: { id } } } = event.HostRequested;
      const key = answered.get(id);
      if (key === undefined) return { unavailable: "guest host request outside the replay slice", required_signers };
      trace(process).push({ event: "assert_signed_by", key });
    } else if ("HostReplied" in event) {
      // The matching reply authorizes the assertion at the host request.
      if (!("Result" in event.HostReplied.reply) || !answered.has(event.HostReplied.reply.Result.id)) {
        return { unavailable: "guest host reply outside the replay slice", required_signers };
      }
    } else if ("Write" in event) {
      const { handle, field, value } = event.Write;
      resource(handle).fields.set(field, value);
    } else if ("Suspend" in event) {
      const { handle, methods: capabilities } = event.Suspend;
      const input = resource(handle);
      const selectors = methods(input.declaration, capabilities, encoding);
      const initial = constructing.has(handle);
      if (initial && (input.steps.length !== 1 || input.steps[0].event !== "enter_constructor")) {
        throw new Error("Expected a simple constructor before initial suspension");
      }
      if (!initial) input.steps.push({ event: "yield_begin" });
      input.steps.push(...selectors.map((method) => ({ event: "register_method" as const, method })));
      if (initial) input.steps.push({ event: "return", result: [0, 0, 0, 0] });
      input.hasMethods = selectors.length > 0;
    } else if ("Retire" in event) {
      const input = resource(event.Retire.handle);
      input.steps.push({ event: "yield_begin" });
      input.hasMethods = false;
    } else {
      // This projection handles already hydrated UTXOs and imported coordinators.
      return { unavailable: "guest event outside the loaded-UTXO replay slice", required_signers };
    }
  }

  if (constructing.size) throw new Error("Missing constructor result");
  for (const [handle, { declaration, fields, steps, hasMethods }] of loaded) {
    if (hasMethods) steps.push({ event: "get_storage", storage: encoding.storage(declaration, fields, handle, "output") });
  }
  return {
    instances: [root, ...[...loaded].filter(([id]) => !created.has(id)).map(([, { steps }]) => steps), ...newInstances],
    input_methods: inputMethods,
    required_signers,
  };
}

export function runInterleaver(
  oracle: string,
  projection: {
    instances: readonly (readonly unknown[])[];
    input_methods: readonly (readonly unknown[])[];
    input_token_owners?: readonly number[];
  },
  verify: boolean,
) {
  const { instances, input_methods, input_token_owners } = projection;
  const result = Bun.spawnSync([oracle, "--interleave"], {
    stdin: Buffer.from(stringifyInterleaverJson({ instances, input_methods, input_token_owners, verify })),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
  // The output includes the statement's exact commitment words.
  const answer = parseInterleaverJson(result.stdout.toString());
  if (typeof answer.rejection === "string") throw new InterleaverRejection(answer.rejection);
  return answer;
}

export type ReplayCapture = {
  instances: readonly (readonly unknown[])[];
  steps: readonly unknown[];
  statement: {
    inputs: readonly { methods: readonly unknown[] }[];
    input_tokens: readonly { owner: number }[];
  };
  coordinators: readonly number[];
  utxos: readonly number[];
  tokens: readonly number[];
};

export function checkCapturedReplay(oracle: string, capture: ReplayCapture) {
  const input = {
    instances: capture.instances,
    input_methods: capture.statement.inputs.map(({ methods }) => methods),
    input_token_owners: capture.statement.input_tokens.map(({ owner }) => owner),
  };
  const result = runInterleaver(oracle, input, true);
  for (const key of ["steps", "statement", "coordinators", "utxos", "tokens"] as const) {
    if (!isDeepStrictEqual(capture[key], result[key])) {
      throw new Error(`Re-interleaving the capture changed its ${key}`);
    }
  }
  return { input, result };
}

export function parseInterleaverJson(output: string) {
  return JSON.parse(output, (_key, value, context) =>
    typeof value === "number" && !Number.isSafeInteger(value) && /^-?\d+$/.test(context.source)
      ? BigInt(context.source)
      : value);
}

export function stringifyInterleaverJson(value: unknown) {
  return JSON.stringify(value, (_key, item) => typeof item === "bigint" ? JSON.rawJSON(item.toString()) : item);
}
