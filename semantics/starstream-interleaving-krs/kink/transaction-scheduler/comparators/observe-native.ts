import assert from "node:assert/strict";
import { join, resolve } from "node:path";

const repository = Bun.env.STARSTREAM_REPOSITORY ?? resolve(import.meta.dir, "../../../../..");
const oracle = Bun.env.STARSTREAM_INTERLEAVING_ORACLE
  ?? join(repository, "target/debug/starstream-interleaving-oracle");

type RootWord = number | bigint;
type Words = RootWord[];
type Identity = number[];
type StorageKind = "utxo" | { token: { interface: number } };
type ResourceArguments = { kinds: number; handles: number[] };
type NativeEvent = {
  event: string;
  effect?: Identity;
  kind?: StorageKind;
  resources?: ResourceArguments;
  [field: string]: unknown;
};
type ValueWithMethods = { storage: Words; methods: Identity[] };
type Statement = {
  entry: { resource_ids: number[]; script: Identity; arguments: Words };
  inputs: ValueWithMethods[];
  outputs: (ValueWithMethods & { utxo: number })[];
  input_tokens: { owner: number; storage: Words }[];
  output_tokens: { token: number; owner: number; storage: Words }[];
  signers: RootWord[];
};
type Accepted = {
  execution: NativeEvent[];
  trace: NativeEvent[];
  statement: Statement;
  coordinators: number[];
  utxos: number[];
  tokens: number[];
};
type Outcome =
  | { accepted: Accepted }
  | { execution_accepted: NativeEvent[] }
  | { rejected: { kind: string; [field: string]: unknown } };

type KinkProcess = { History: { events: unknown[] } };
type KinkInputMethods = { Methods: { selectors: unknown[][] } };
type KinkTask =
  | { ScheduleExecution: { processes: KinkProcess[] } }
  | { ScheduleTransaction: { processes: KinkProcess[]; input_methods: KinkInputMethods[]; input_token_owners: unknown[] } };

function parseExactJson(text: string) {
  return JSON.parse(text, (_key, value, context) =>
    typeof value === "number" && !Number.isSafeInteger(value) && /^-?\d+$/.test(context.source)
      ? BigInt(context.source)
      : value);
}

function stringifyExactJson(value: unknown) {
  return JSON.stringify(value, (_key, item) => typeof item === "bigint" ? JSON.rawJSON(item.toString()) : item);
}

function toWireInt(value: unknown): RootWord {
  if (typeof value === "number" || typeof value === "bigint") return value;
  if (typeof value === "string" && /^-?\d+$/.test(value)) return BigInt(value);
  assert.fail(`Expected integer wire value, got ${JSON.stringify(value)}`);
}

function toWireInts(values: unknown): RootWord[] {
  assert.ok(Array.isArray(values));
  return values.map(toWireInt);
}

function identity(words?: number[]) {
  assert.ok(words?.length === 8);
  return [1, 0, 3, 2, 5, 4, 7, 6].map(index => {
    const word = words[index];
    assert.ok(word !== undefined && Number.isSafeInteger(word) && word >= 0 && word <= 0xffff_ffff);
    return word.toString(16).padStart(8, "0");
  }).join("");
}

function fromIdentityHex(hex: unknown): number[] {
  assert.ok(typeof hex === "string" && /^[0-9a-f]{64}$/i.test(hex), `Expected 64-hex identity, got ${String(hex)}`);
  const chunks = Array.from({ length: 8 }, (_, index) => Number.parseInt(hex.slice(index * 8, (index + 1) * 8), 16));
  return [1, 0, 3, 2, 5, 4, 7, 6].map(index => chunks[index]!);
}

const constructors = {
  add_effect_handler: "AddEffectHandler",
  assert_signed_by: "AssertSignedBy",
  attach: "Attach",
  begin_execution: "BeginExecution",
  call_coordinator: "CallCoordinator",
  call_method: "CallMethod",
  enter_attach: "EnterAttach",
  enter_call: "EnterCall",
  enter_constructor: "EnterConstructor",
  enter_effect_handler: "EnterEffectHandler",
  enter_mint: "EnterMint",
  exit_effect_handler: "ExitEffectHandler",
  finalize_coordinator: "FinalizeCoordinator",
  finish_transaction: "FinishTransaction",
  get_storage: "GetStorage",
  get_token_storage: "GetTokenStorage",
  has_method: "HasMethod",
  mint: "Mint",
  new_utxo: "NewUtxo",
  pop_effect_handler_frame: "PopEffectHandlerFrame",
  preload_method: "PreloadMethod",
  push_effect_handler_frame: "PushEffectHandlerFrame",
  raise_effect: "RaiseEffect",
  read_abi: "ReadAbi",
  receive_call_result: "ReceiveCallResult",
  receive_new_resource_handle: "ReceiveNewResourceHandle",
  register_method: "RegisterMethod",
  resume_effect: "ResumeEffect",
  return: "Return",
  set_storage: "SetStorage",
  skip_consumed: "SkipConsumed",
  skip_effect_handler: "SkipEffectHandler",
  upcast: "Upcast",
  yield_begin: "YieldBegin",
} as const;

const eventByConstructor = Object.fromEntries(
  Object.entries(constructors).map(([event, constructor]) => [constructor, event]),
) as Record<string, keyof typeof constructors>;

function fromStorageKind(kind: unknown): StorageKind {
  if (kind === "Utxo") return "utxo";
  assert.ok(kind && typeof kind === "object" && "Token" in kind);
  const token = (kind as { Token: { interface: unknown } }).Token;
  return { token: { interface: Number(toWireInt(token.interface)) } };
}

function fromResources(resources: unknown): ResourceArguments {
  assert.ok(resources && typeof resources === "object" && "Args" in resources);
  const args = (resources as { Args: { kinds: unknown; handles: unknown } }).Args;
  const kinds = Number(toWireInt(args.kinds));
  const handles = toWireInts(args.handles).map(Number);
  assert.ok(Number.isInteger(kinds) && kinds >= 0 && kinds <= 255);
  assert.equal(handles.length, 4);
  assert.ok(handles.every(handle => Number.isInteger(handle) && handle >= 0 && handle <= 0xffff_ffff));
  return { kinds, handles };
}

function fromEventTerm(term: unknown): NativeEvent {
  if (typeof term === "string") {
    const event = eventByConstructor[term];
    assert.ok(event, `Unknown unit event constructor ${term}`);
    return { event };
  }
  assert.ok(term && typeof term === "object" && !Array.isArray(term));
  const entries = Object.entries(term);
  assert.equal(entries.length, 1);
  const [constructor, rawFields] = entries[0]!;
  const event = eventByConstructor[constructor];
  assert.ok(event, `Unknown event constructor ${constructor}`);
  assert.ok(rawFields && typeof rawFields === "object" && !Array.isArray(rawFields));
  const payload: NativeEvent = { event };
  for (const [key, value] of Object.entries(rawFields)) {
    if (key === "effect") {
      payload.effect = fromIdentityHex(value);
    } else if (key === "kind") {
      payload.kind = fromStorageKind(value);
    } else if (key === "resources") {
      payload.resources = fromResources(value);
    } else if (typeof value === "boolean") {
      payload[key] = value;
    } else if (Array.isArray(value)) {
      payload[key] = toWireInts(value);
    } else {
      payload[key] = toWireInt(value);
    }
  }
  return payload;
}

function toOracleInput(task: KinkTask) {
  if ("ScheduleExecution" in task) {
    return {
      mode: "execution",
      processes: task.ScheduleExecution.processes.map(({ History }) => History.events.map(fromEventTerm)),
    };
  }
  assert.ok("ScheduleTransaction" in task, "Expected ScheduleExecution or ScheduleTransaction");
  const { processes, input_methods, input_token_owners } = task.ScheduleTransaction;
  return {
    processes: processes.map(({ History }) => History.events.map(fromEventTerm)),
    input_methods: input_methods.map(({ Methods }) => Methods.selectors.map(toWireInts)),
    input_token_owners: toWireInts(input_token_owners),
  };
}

function eventTerm({ event, effect, kind, resources, ...fields }: NativeEvent) {
  assert.ok(Object.hasOwn(constructors, event), event);
  const constructor = constructors[event as keyof typeof constructors];
  const payload = {
    ...fields,
    ...effect && { effect: identity(effect) },
    ...kind && { kind: kind === "utxo" ? "Utxo" : { Token: kind.token } },
    ...resources && { resources: { Args: resources } },
  };
  return Object.keys(payload).length ? { [constructor]: payload } : constructor;
}

function resultTerm(outcome: Outcome) {
  if ("execution_accepted" in outcome) {
    return { ExecutionAccepted: { events: outcome.execution_accepted.map(eventTerm) } };
  }
  if ("rejected" in outcome) {
    const { kind, ...fields } = outcome.rejected;
    if (kind === "UnhandledEffect" && Array.isArray(fields.effect)) fields.effect = identity(fields.effect);
    return { Rejected: { error: Object.keys(fields).length ? { [kind]: fields } : kind } };
  }
  const { execution, trace, statement, coordinators, utxos, tokens } = outcome.accepted;
  const { entry, inputs, outputs, input_tokens, output_tokens, signers } = statement;
  return {
    TransactionAccepted: {
      events: trace.map(eventTerm),
      execution_size: execution.length,
      coordinators,
      utxos,
      tokens,
      statement: {
        Statement: {
          entry: { Entry: entry },
          inputs: inputs.map(input => ({ InputUtxo: input })),
          outputs: outputs.map(output => ({ OutputUtxo: output })),
          input_tokens: input_tokens.map(input => ({ InputToken: input })),
          output_tokens: output_tokens.map(output => ({ OutputToken: output })),
          signers,
        },
      },
    },
  };
}

const request = parseExactJson(await Bun.stdin.text()) as { protocol: string; inputs: { task: KinkTask } };
assert.equal(request.protocol, "kink-implementation/6");
const nativeInput = toOracleInput(request.inputs.task);
const run = Bun.spawnSync([oracle, "--schedule"], {
  stdin: Buffer.from(stringifyExactJson(nativeInput)),
});
assert.equal(run.exitCode, 0, run.stderr.toString());
const outcome = parseExactJson(run.stdout.toString()) as Outcome;
console.log(stringifyExactJson({ end: "final", cells: { result: resultTerm(outcome) }, readings: [] }));
