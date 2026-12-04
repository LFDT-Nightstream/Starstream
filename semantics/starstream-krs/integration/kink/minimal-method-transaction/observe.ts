import assert from "node:assert/strict";
import { chmod, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { invokeExport } from "../../../interpret/run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { capturedCheckpoint, guestTrace, type ByteString } from "../handoffs/guest-transaction";
import { observeFreshUtxoPrefix, projectFreshUtxo, type FreshUtxoStep as TraceStep } from "../handoffs/fresh-utxo-replay";
import { parseInterleaverJson, stringifyInterleaverJson, type Root } from "../handoffs/interleave";

const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const repository = resolve(import.meta.dir, "../../../../..");
const storageCounter = Bun.argv.includes("--storage-counter");
const entry_path = storageCounter ? "storage-counter.star" : "minimal-method-call.star";

function command(argv: string[], options: { stdin?: Buffer; env?: Record<string, string | undefined> } = {}) {
  const run = Bun.spawnSync(argv, options);
  assert.equal(run.exitCode, 0, run.stderr.toString());
  return run.stdout;
}

function pinned(path: string) {
  return command(["git", "-C", repository, "show", `${pin}:${path}`]).toString();
}

function scalar(value: unknown): number {
  assert.ok(typeof value === "number" && Number.isSafeInteger(value));
  return value;
}

function scalarRoot(words: Root) {
  assert.deepEqual(words.slice(1), [0, 0, 0]);
  return scalar(words[0]);
}

async function projectGuest(source: ByteString, executionOnly: boolean) {
  const graph = await loadFixtureGraph({ source, entry_path, workspace: false, fixture_sources: [], fixture_paths: [] });
  const end = invokeExport(elaborateGraph(graph), { contract: entry_path, name: "example", arguments: [] });
  assert.equal(end.class, "finished");
  const { handle, checkpoint } = capturedCheckpoint(end);
  const { instance_events, application_events } = guestTrace(end);
  assert.deepEqual(application_events, []);
  const { instances, constructorArguments, calls } = projectFreshUtxo(instance_events, handle, checkpoint, executionOnly);
  const [call] = calls;
  assert.equal(calls.length, 1);
  assert.equal(constructorArguments.length, 1);
  assert.equal(call.arguments.length, 1);
  return {
    instances,
    constructorArgument: scalar(constructorArguments[0]),
    methodArgument: scalar(call.arguments[0]),
    storage: checkpoint.storage,
  };
}

type Execution = { trace: TraceStep[]; process_count: number };
type Transaction = Execution & {
  statement: {
    inputs: unknown[];
    input_tokens: unknown[];
    output_tokens: unknown[];
    outputs: { utxo: number; storage: Root; methods: readonly number[][] }[];
    signers: unknown[];
    entry: { arguments: Root; script: readonly number[] };
  };
  storage_fields: string[] | null;
  scalar_storage: Record<string, unknown> | null;
};
type Index = { "#bigint": string };
type Resource = { tag: string; value: Index };
type State = {
  tx_phase: { tag: string }; tx_entry: { tag: string }; curr: Resource;
  call_stack: unknown[]; output_cursor: Index; outputs_seen: Index;
  next_utxo_id: Index; abi_read_remaining: Index;
  enabled_methods: { "#map": [Resource, { "#set": string[] }][] };
  abi_registrations: { "#map": [Resource, string[]][] };
  utxo_lifecycle: { "#map": [Resource, { tag: string }][] };
  resource_resolver: { "#map": [{ holder: Resource; handle: Index }, Resource][] };
};
type Replay = { states: { state: State }[] };

function callPrefix(trace: TraceStep[]) {
  const { entry: enter, allocate: create, bound, registered, calls, returns: unitReturns } = observeFreshUtxoPrefix(trace);
  const [call] = calls;
  assert.equal(calls.length, 1);
  assert.deepEqual(registered, [call.method]);
  return { enter, create, bound, call, unitReturns };
}

function observeExecution({ trace, process_count }: Execution, replay: Replay, guest?: Awaited<ReturnType<typeof projectGuest>>) {
  const { enter, create, bound, call, unitReturns } = callPrefix(trace);
  const initial = replay.states[0]?.state;
  const terminal = replay.states.at(-1)?.state;
  assert.ok(initial && terminal);
  assert.equal(replay.states.length, trace.length + 2);
  assert.deepEqual(replay.states.at(-2)?.state, terminal);
  assert.equal(initial.tx_phase.tag, "Loading");
  assert.equal(initial.tx_entry.tag, "None");
  assert.equal(terminal.tx_phase.tag, "Running");
  assert.equal(terminal.tx_entry.tag, "None");
  assert.equal(terminal.curr.tag, "Coord");
  assert.deepEqual(terminal.call_stack, []);
  assert.equal(terminal.output_cursor["#bigint"], "0");
  assert.equal(terminal.outputs_seen["#bigint"], "0");
  assert.equal(terminal.abi_read_remaining["#bigint"], "0");

  const bindings = terminal.resource_resolver["#map"].filter(([key]) => key.handle["#bigint"] === String(bound.resource));
  assert.equal(bindings.length, 1);
  const [binding] = bindings;
  const [key, utxo] = binding;
  assert.equal(key.holder.tag, "Coord");
  assert.equal(utxo.tag, "Utxo");
  const sameUtxo = (resource: Resource) => resource.tag === utxo.tag &&
    resource.value["#bigint"] === utxo.value["#bigint"];
  const enabled = terminal.enabled_methods["#map"].find(([resource]) => sameUtxo(resource))?.[1]["#set"];
  const registered = terminal.abi_registrations["#map"].find(([resource]) => sameUtxo(resource))?.[1];
  const lifecycle = terminal.utxo_lifecycle["#map"].find(([resource]) => sameUtxo(resource))?.[1].tag;
  assert.ok(enabled && registered?.length === 1);
  assert.deepEqual(enabled, registered);
  assert.equal(lifecycle, "Live");

  if (Bun.argv.includes("--detail")) {
    console.error(stringifyInterleaverJson({
      constructor_identity: create.constructor,
      constructor_arguments: create.arguments,
      method_arguments: call.arguments,
      root_script: enter.method,
      local_handle: bound.resource,
    }));
  }
  return {
    mode: "execution-only",
    phases: [initial.tx_phase.tag, terminal.tx_phase.tag],
    terminal_coordinator: Number(terminal.curr.value["#bigint"]),
    terminal_call_stack_depth: terminal.call_stack.length,
    process_count,
    events: trace.map(({ event }) => event),
    constructor_argument: guest?.constructorArgument ?? scalarRoot(create.arguments),
    method_argument: guest?.methodArgument ?? scalarRoot(call.arguments),
    unit_returns: unitReturns,
    entry_arguments: enter.arguments,
    transaction_entry: terminal.tx_entry.tag,
    method_selector: call.method,
    terminal_utxo: {
      index: Number(utxo.value["#bigint"]),
      lifecycle,
      enabled_methods: enabled,
      allocated_count: Number(terminal.next_utxo_id["#bigint"]),
    },
    output_cursor: Number(terminal.output_cursor["#bigint"]),
    outputs_seen: Number(terminal.outputs_seen["#bigint"]),
  };
}

function observe(transaction: Transaction, replay: Replay, guest?: Awaited<ReturnType<typeof projectGuest>>) {
  const { trace, statement } = transaction;
  const initial = replay.states[0]?.state;
  const terminal = replay.states.at(-1)?.state;
  assert.ok(initial && terminal);
  assert.equal(replay.states.length, trace.length + 2);
  assert.equal(initial.tx_phase.tag, "Loading");
  assert.deepEqual(replay.states.at(-2)?.state, terminal);
  assert.equal(terminal.tx_phase.tag, "Finished");
  assert.equal(terminal.tx_entry.tag, "Some");
  assert.equal(terminal.curr.tag, "Coord");
  assert.deepEqual(terminal.call_stack, []);
  assert.equal(trace.length, 16);
  const { enter, create, call, unitReturns } = callPrefix(trace.slice(0, 12));
  const [getter, abi, finalizer, finish] = trace.slice(12);
  assert.ok(getter.event === "get_storage" && abi.event === "read_abi" &&
    finalizer.event === "finalize_coordinator" && finish.event === "finish_transaction");
  assert.deepEqual(enter.method, statement.entry.script);
  assert.deepEqual(enter.arguments, statement.entry.arguments);
  assert.deepEqual(call.method, abi.method);
  const [output] = statement.outputs;
  assert.equal(statement.outputs.length, 1);
  assert.deepEqual(output.methods, [abi.method]);
  assert.deepEqual(output.storage, getter.storage);
  const beforeFinalization = replay.states[trace.indexOf(getter)].state;
  assert.equal(beforeFinalization.tx_phase.tag, "Running");
  assert.deepEqual(beforeFinalization.call_stack, []);
  if (storageCounter) {
    assert.equal(transaction.process_count, 2);
    assert.deepEqual(statement.entry.arguments, [0, 0, 0, 0]);
    if (guest) assert.deepEqual(Object.keys(guest.storage), ["count"]);
  }
  const storage = guest?.storage ?? transaction.scalar_storage;
  const value = {
    mode: "transaction",
    phases: [initial.tx_phase.tag, beforeFinalization.tx_phase.tag, terminal.tx_phase.tag],
    terminal_coordinator: Number(terminal.curr.value["#bigint"]),
    process_count: transaction.process_count,
    events: trace.map(({ event }) => event),
    constructor_argument: guest?.constructorArgument ?? scalarRoot(create.arguments),
    method_argument: guest?.methodArgument ?? scalarRoot(call.arguments),
    unit_returns: unitReturns,
    entry_arguments: statement.entry.arguments,
    input_utxos: statement.inputs.length,
    input_tokens: statement.input_tokens.length,
    signers: statement.signers,
    output_utxo: output.utxo,
    ...(storageCounter ? { source_storage: { count: scalar(storage?.count) } } : {}),
    output_tokens: statement.output_tokens.length,
    method_selector: call.method,
    output_cursor: Number(terminal.output_cursor["#bigint"]),
    outputs_seen: Number(terminal.outputs_seen["#bigint"]),
  };
  if (Bun.argv.includes("--detail")) {
    console.error(stringifyInterleaverJson({
      constructor_identity: create.constructor, storage_root: output.storage,
      constructor_arguments: create.arguments, method_arguments: call.arguments,
      root_script: statement.entry.script,
      storage_fields: guest ? Object.keys(guest.storage) : transaction.storage_fields,
      ...(storageCounter ? { storage_scalars: storage } : {}),
    }));
  }
  return value;
}

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: { source: ByteString; entry_path: string; workspace: boolean };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, entry_path);
assert.equal(inputs.workspace, false);
const source = Buffer.from(inputs.source.$hex, "hex").toString();
const common = pinned("starstream-proving-runtime/tests/common/mod.rs");
const original = storageCounter
  ? /^pub const STORAGE_COUNTER: &str = r#"([\s\S]*?)"#;/m.exec(common)?.[1]
  : /^pub const MINIMAL_METHOD_CALL: &str = r#"([\s\S]*?)"#;/m.exec(common)?.[1];
assert.equal(source, original);
const mode = Bun.argv[2];
assert.ok(mode === "native-capture" || mode === "guest-projection");
const oracle = Bun.env.STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE;
assert.ok(oracle, "Set STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE to the pinned adapter");
const quint = join(repository, "starstream-interleaving-spec/node_modules/.bin/quint");
const version = JSON.parse(pinned("starstream-interleaving-spec/package.json")).devDependencies["@informalsystems/quint"];
assert.equal(command([quint, "--version"]).toString().trim(), version);
const executionOnly = Bun.argv.includes("--execution-only");
assert.ok(!storageCounter || !executionOnly);
const guest = mode === "guest-projection" ? await projectGuest(inputs.source, executionOnly) : undefined;
const request = guest ? { instances: guest.instances } : { source };
const scratch = await mkdtemp(join(tmpdir(), "starstream-minimal-quint-"));
try {
  const shim = join(scratch, "quint");
  await Bun.write(shim, Bun.file(join(import.meta.dir, "../token-replay/minted-quint/capture-quint.ts")));
  await chmod(shim, 0o700);
  const itf = join(scratch, "transaction.json");
  const args = executionOnly ? [oracle, mode, "--execution-only"] : [oracle, mode];
  if (storageCounter && mode === "native-capture") args.push("--storage-counter-statement");
  const result = command(args, {
    stdin: Buffer.from(stringifyInterleaverJson({ ...request, quint: shim })),
    env: { ...Bun.env, STARSTREAM_MINT_QUINT: quint, STARSTREAM_MINT_ITF: itf },
  });
  const observed = parseInterleaverJson(result.toString());
  const replay = await Bun.file(itf).json();
  const observation = executionOnly ? observeExecution(observed, replay, guest) : observe(observed, replay, guest);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: stringifyInterleaverJson(observation) }, readings: [] }));
} finally {
  await rm(scratch, { recursive: true, force: true });
}
