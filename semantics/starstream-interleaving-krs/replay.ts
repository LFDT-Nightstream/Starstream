// Native scheduled, UTXO-only traces. Every transition consumes a KRS
// successor. No intermediate execution checkpoints come from the fixture.
import assert from "node:assert/strict";
import { join } from "node:path";
import { runDefinition } from "../starstream-krs/krs-run";

export const replayModulus = 18446744069414584321n;
export const commitmentModulus = 18446744073709551557n;

function integer(value: unknown): bigint {
  if (typeof value === "bigint") return value;
  if (typeof value === "number" && Number.isSafeInteger(value)) return BigInt(value);
  if (typeof value === "string" && /^-?\d+$/.test(value)) return BigInt(value);
  if (JSON.isRawJSON(value)) return integer(JSON.stringify(value));
  throw new Error("Expected an exact integer");
}

function unsigned(value: unknown, limit: bigint): bigint {
  const word = integer(value);
  if (word < 0n || word >= limit) throw new RangeError(`Expected a word in [0, ${limit})`);
  return word;
}

// Replay and the commitment transcript have different fields. Only the
// intersection admits a comparison, using the original unsigned wire word.
export function centeredWord(value: unknown) {
  const word = unsigned(value, replayModulus);
  return word > replayModulus / 2n ? word - replayModulus : word;
}

export function replayWord(value: unknown) {
  const word = integer(value);
  if (word < -(replayModulus / 2n) || word > replayModulus / 2n) {
    throw new RangeError("Expected a centered replay word");
  }
  return word < 0n ? replayModulus + word : word;
}

export function commitmentWord(value: unknown) {
  return unsigned(value, commitmentModulus);
}

function u32(value: unknown) {
  return Number(unsigned(value, 1n << 32n));
}

function words(value: unknown, count: number) {
  assert.ok(Array.isArray(value) && value.length === count, `Expected ${count} words`);
  return value;
}

const handles = (value: unknown) => words(value, 4).map(u32);
const identity = (value: unknown) => words(value, 8).map(u32);
const root = (value: unknown) => words(value, 4).map(centeredWord);

function lanes(value: unknown) {
  const args = value as { kinds: number; handles: number[] };
  return { Args: { kinds: Number(unsigned(args.kinds, 256n)), handles: handles(args.handles) } };
}

function entry(value: unknown) {
  const x = value as { resource_ids: unknown; script: unknown; arguments: unknown };
  return { resource_ids: handles(x.resource_ids), script: identity(x.script), arguments: root(x.arguments) };
}

type Event = { event: string; [key: string]: unknown };

function executionStep(step: Event) {
  switch (step.event) {
    case "enter_call":
      return { Enter: { resources: lanes(step.resources), identity: identity(step.method), arguments: root(step.arguments) } };
    case "call_coordinator":
      return { CallCoordinator: { resources: lanes(step.resources), script: identity(step.script), arguments: root(step.arguments) } };
    case "call_method":
      return { CallMethod: { handle: u32(step.resource), method: identity(step.method), arguments: root(step.arguments) } };
    case "return": return { Return: { result: root(step.result) } };
    case "receive_call_result": return { ReceiveResult: { result: root(step.result) } };
    case "upcast": return { Upcast: { source: u32(step.source), destination: u32(step.result) } };
    case "has_method":
      assert.equal(typeof step.present, "boolean");
      return { HasMethod: { resource: u32(step.resource), method: identity(step.method), present: step.present } };
    case "yield_begin": return "YieldBegin";
    case "register_method": return { RegisterMethod: { method: identity(step.method) } };
    case "new_utxo": return { NewUtxo: { constructor: identity(step.constructor), arguments: root(step.arguments) } };
    case "enter_constructor": return { EnterConstructor: { constructor: identity(step.constructor), arguments: root(step.arguments) } };
    case "receive_new_resource_handle": return { ReceiveResource: { handle: u32(step.resource) } };
    case "assert_signed_by": return { AssertSigned: { key: unsigned(step.key, 1n << 64n) } };
    default: throw new Error(`Outside UTXO execution replay: ${step.event}`);
  }
}

export function runInterleaving(definition: string, inputs: Record<string, unknown>) {
  const flags = Object.entries(inputs).flatMap(([name, value]) => [
    "--input", name + "=" + JSON.stringify(value, (_k, v) => typeof v === "bigint" ? JSON.rawJSON(String(v)) : v),
  ]);
  const result = runDefinition("starstream-interleaving-krs", definition,
    "--manifest-path", join(import.meta.dir, "Cargo.toml"), ...flags);
  assert.equal(result.class, "finished", result.reason);
  return result.cells.result;
}

type Utxo = { Utxo: { id: number } };
type Methods = number[][];
type Statement = {
  inputs: { storage: unknown; methods: unknown[] }[];
  input_tokens: unknown[];
  output_tokens: unknown[];
  entry: unknown;
  signers: unknown[];
};
type Replayed = {
  state: { State: {
    phase: string;
    live: [Utxo, boolean][];
    enabled: { Enabled: { instance: Utxo; methods: Methods } }[];
    resolver: { Bound: { handle: number; holder: unknown; target: unknown } }[];
    frames: unknown[];
  } };
  registry: [Utxo, Methods][];
  next_coordinator_id: number;
  next_utxo_id: number;
  next_token_id: number;
  pending_resources: number[];
};
const utxo = (id: number) => ({ Utxo: { id } });
const disabled = (index: number) => ({ outcome: "disabled" as const, index });

// Return the first disabled action's absolute zero-based trace index, or the
// checkpoint at the output boundary. Wire errors and unsupported actions throw.
export function replayScheduled(capture: { steps: readonly unknown[]; statement: unknown }) {
  const steps = capture.steps as readonly Event[];
  const tx = capture.statement as Statement;
  assert.equal(tx.input_tokens.length + tx.output_tokens.length, 0, "Expected a UTXO-only transaction");
  const input_storage = tx.inputs.map(input => root(input.storage));
  let loaded_methods: Methods[] = [];
  let begin = 0;
  for (; begin < steps.length; begin++) {
    const step = steps[begin];
    if (step.event === "begin_execution") break;
    const checkpoint = { State: { phase: "Loading", next_token: 0, declared_tokens: 0, input_storage, loaded_methods } };
    let PGM;
    if (step.event === "set_storage" && step.kind === "utxo") {
      PGM = { SetStorage: { checkpoint, storage: root(step.storage) } };
    } else if (step.event === "preload_method") {
      PGM = { Preload: { checkpoint, method: identity(step.method) } };
    } else {
      throw new Error(`Outside UTXO loading replay: ${step.event}`);
    }
    const loaded = runInterleaving("transaction-loading", { PGM }) as "Disabled" | { Advanced: { loaded_methods: Methods[] } };
    if (loaded === "Disabled") return disabled(begin);
    loaded_methods = loaded.Advanced.loaded_methods;
  }
  if (begin === steps.length) return disabled(begin);
  // Quint binds the ordered preload lists to statement methods at finish_transaction.

  const output = steps.findIndex(step => ["get_storage", "read_abi", "skip_consumed", "finalize_coordinator", "finish_transaction"].includes(step.event));
  const outputStart = output < 0 ? steps.length : output;
  const loaded = { Loaded: {
    next_utxo_id: loaded_methods.length, declared_utxos: tx.inputs.length,
    last_input_has_abi: !loaded_methods.length || loaded_methods.at(-1)!.length > 0,
    next_token_id: 0, declared_tokens: 0,
  } };
  const actions = [
    { Begin: { ...entry(steps[begin]), entry: { Declared: entry(tx.entry) }, loaded } },
    ...steps.slice(begin + 1, outputStart).map(executionStep),
    "Complete",
  ];
  const enabled = loaded_methods.map((list, id) => ({ Enabled: {
    instance: utxo(id), methods: [...new Map(list.map(method => [method.join(","), method])).values()],
  } }));
  const result = runInterleaving("transaction-execution", {
    PGM: { Replay: { steps: actions } },
    NEXT_COORDINATOR_ID: 1, NEXT_UTXO_ID: loaded_methods.length, NEXT_TOKEN_ID: 0,
    SIGNERS: { $set: [...new Set(tx.signers.map(value => unsigned(value, 1n << 64n)))] },
    CHECKPOINT: { State: {
      phase: "Loading", invocation: "Executing", current: { Coord: { id: 0 } },
      effect_head: [], effect_depth: 0, instances: [], frames: [], resolver: [], enabled,
      live: { $map: loaded_methods.map((_, id) => [utxo(id), true]) },
    } },
    ABI_REGISTRY: { $map: loaded_methods.map((methods, id) =>
      [utxo(id), { $list: methods.map(method => ({ $list: method })) }]) },
  }) as { Stopped: { index: number } } | { Replayed: Replayed };
  if ("Stopped" in result) return disabled(begin + result.Stopped.index);
  // The KRS end encoder emits {} for an empty map and pairs for structured keys.
  const replayed = result.Replayed;
  if (!Array.isArray(replayed.registry)) {
    assert.deepEqual(replayed.registry, {});
    replayed.registry = [];
  }
  if (!Array.isArray(replayed.state.State.live)) {
    assert.deepEqual(replayed.state.State.live, {});
    replayed.state.State.live = [];
  }
  return { outcome: "replayed" as const, outputStart, loaded_methods, ...replayed };
}

// Compare an already scheduled history, including deliberate changes to it.
// An unavailable verifier or unclassified error cannot count as a refusal.
export function verifyScheduled({ steps, statement }: { steps: readonly unknown[]; statement: unknown }) {
  const oracle = Bun.env.STARSTREAM_DIGEST_BOUNDARY_ORACLE ??
    join(import.meta.dir, "../../target/debug/starstream-interleaving-oracle");
  const result = Bun.spawnSync([oracle, "--verify-scheduled"], {
    stdin: Buffer.from(JSON.stringify({ steps, statement }, (_k, value) =>
      typeof value === "bigint" ? JSON.rawJSON(value.toString()) : value)),
  });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return JSON.parse(result.stdout.toString()) as
    { outcome: "verified" | "incomplete" } | { outcome: "disabled"; index: number };
}
