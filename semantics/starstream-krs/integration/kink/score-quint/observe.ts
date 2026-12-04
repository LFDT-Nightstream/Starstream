import assert from "node:assert/strict";
import { chmod, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { invokeExport } from "../../../interpret/run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { observeFreshUtxoPrefix, projectFreshUtxo, type FreshUtxoStep } from "../handoffs/fresh-utxo-replay";
import { capturedCheckpoint, guestTrace, type ByteString } from "../handoffs/guest-transaction";
import { parseInterleaverJson, stringifyInterleaverJson, type Root } from "../handoffs/interleave";

const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const repository = resolve(import.meta.dir, "../../../../..");
const entry_path = "score.star";

function command(argv: string[], options: { stdin?: Buffer; env?: Record<string, string | undefined> } = {}) {
  const run = Bun.spawnSync(argv, options);
  assert.equal(run.exitCode, 0, run.stderr.toString());
  return run.stdout;
}

function pinned(path: string) {
  return command(["git", "-C", repository, "show", `${pin}:${path}`]);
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
  const projection = projectFreshUtxo(instance_events, handle, checkpoint, executionOnly);
  assert.deepEqual(projection.constructorArguments, []);
  return { ...projection, storage: checkpoint.storage };
}

type Index = { "#bigint": string };
type Resource = { tag: string; value: Index };
type State = {
  tx_phase: { tag: string }; tx_entry: { tag: string }; curr: Resource;
  call_stack: unknown[]; output_cursor: Index; outputs_seen: Index;
  next_utxo_id: Index;
  abi_registrations: { "#map": [Resource, string[]][] };
  enabled_methods: { "#map": [Resource, { "#set": string[] }][] };
  utxo_lifecycle: { "#map": [Resource, { tag: string }][] };
  resource_resolver: { "#map": [{ holder: Resource; handle: Index }, Resource][] };
};
type Replay = { states: { state: State }[] };
type Execution = { trace: FreshUtxoStep[]; process_count: number };
type Transaction = Execution & {
  statement: {
    entry: { arguments: Root; script: readonly number[] };
    inputs: unknown[];
    input_tokens: unknown[];
    outputs: { utxo: number; methods: readonly number[][]; storage: Root }[];
    output_tokens: unknown[];
    signers: unknown[];
  };
  storage_fields: string[] | null;
  scalar_storage: Record<string, unknown> | null;
};
type Guest = Awaited<ReturnType<typeof projectGuest>>;

function observe(execution: Execution, replay: Replay, executionOnly: boolean, guest?: Guest) {
  const { trace, process_count } = execution;
  const boundary = executionOnly ? trace.length : trace.findIndex(step => step.event === "get_storage");
  assert.ok(boundary > 0);
  const prefix = observeFreshUtxoPrefix(trace.slice(0, boundary));
  const { entry, allocate, bound, registered, calls, returns } = prefix;
  assert.deepEqual(allocate.arguments, [0, 0, 0, 0]);
  assert.ok(returns.every(words => words.every(word => word === 0)));
  assert.equal(replay.states.length, trace.length + 2);
  const initial = replay.states[0].state;
  const afterExecution = replay.states[boundary].state;
  const terminal = replay.states.at(-1)!.state;
  assert.deepEqual(replay.states.at(-2)?.state, terminal);
  assert.equal(initial.tx_phase.tag, "Loading");
  assert.equal(afterExecution.tx_phase.tag, "Running");
  assert.equal(terminal.tx_phase.tag, executionOnly ? "Running" : "Finished");
  assert.equal(terminal.tx_entry.tag, executionOnly ? "None" : "Some");
  assert.equal(afterExecution.curr.tag, "Coord");
  assert.deepEqual(afterExecution.call_stack, []);
  assert.deepEqual(terminal.call_stack, []);

  const bindings = afterExecution.resource_resolver["#map"].filter(([key]) => key.handle["#bigint"] === String(bound.resource));
  assert.equal(bindings.length, 1);
  const [[, utxo]] = bindings;
  assert.equal(utxo.tag, "Utxo");
  const sameUtxo = (resource: Resource) => resource.tag === "Utxo" && resource.value["#bigint"] === utxo.value["#bigint"];
  const registeredOrder = afterExecution.abi_registrations["#map"].find(([resource]) => sameUtxo(resource))?.[1];
  const enabled = afterExecution.enabled_methods["#map"].find(([resource]) => sameUtxo(resource))?.[1]["#set"];
  const lifecycle = afterExecution.utxo_lifecycle["#map"].find(([resource]) => sameUtxo(resource))?.[1].tag;
  assert.ok(registeredOrder && enabled);
  assert.equal(registeredOrder.length, registered.length);
  assert.deepEqual([...enabled].sort(), [...registeredOrder].sort());
  assert.equal(lifecycle, "Live");
  if (guest) {
    assert.equal(guest.calls.length, calls.length);
    assert.ok(guest.calls.every(call => call.arguments.length === 1));
  }
  const observation = {
    mode: executionOnly ? "execution-only" : "transaction",
    phases: [initial.tx_phase.tag, afterExecution.tx_phase.tag, terminal.tx_phase.tag],
    terminal_coordinator: Number(terminal.curr.value["#bigint"]),
    terminal_stack_depth: terminal.call_stack.length,
    process_count,
    execution_events: trace.slice(0, boundary).map(({ event }) => event),
    calls: calls.map((call, index) => ({
      selector: call.method,
      argument: guest ? scalar(guest.calls[index].arguments[0]) : scalarRoot(call.arguments),
    })),
    registrations: registered,
    unit_returns: returns,
    utxo: {
      index: Number(utxo.value["#bigint"]), lifecycle,
      allocated: Number(afterExecution.next_utxo_id["#bigint"]), enabled_in_registration_order: registeredOrder,
    },
    finalized: { cursor: Number(terminal.output_cursor["#bigint"]), outputs: Number(terminal.outputs_seen["#bigint"]) },
  };
  const artifact = {
    entry_identity: entry.method, constructor_identity: allocate.constructor, handle_alias: bound.resource,
    method_arguments: calls.map(call => call.arguments),
  };
  if (executionOnly) {
    assert.deepEqual(observation.finalized, { cursor: 0, outputs: 0 });
    if (Bun.argv.includes("--detail")) console.error(stringifyInterleaverJson(artifact));
    return observation;
  }

  const transaction = execution as Transaction;
  const [output] = transaction.statement.outputs;
  const suffix = trace.slice(boundary);
  const [getter, ...remaining] = suffix;
  assert.ok(getter.event === "get_storage");
  const reads = remaining.slice(0, -2);
  const finalizer = remaining.at(-2);
  const finish = remaining.at(-1);
  assert.ok(reads.every(step => step.event === "read_abi"));
  assert.equal(finalizer?.event, "finalize_coordinator");
  assert.equal(finish?.event, "finish_transaction");
  assert.deepEqual(reads.map(step => step.method), registered);
  assert.deepEqual(output.storage, getter.storage);
  assert.deepEqual(output.methods, registered);
  assert.deepEqual(transaction.statement.entry, { arguments: entry.arguments, script: entry.method });
  assert.equal(transaction.statement.outputs.length, 1);
  const sourceStorage = guest?.storage ?? transaction.scalar_storage;
  assert.ok(sourceStorage);
  if (Bun.argv.includes("--detail")) console.error(stringifyInterleaverJson({
    ...artifact, storage_root: output.storage, storage_fields: guest ? Object.keys(guest.storage) : transaction.storage_fields,
  }));
  return {
    ...observation,
    finalization_events: suffix.map(({ event }) => event),
    statement: {
      input_utxos: transaction.statement.inputs.length, input_tokens: transaction.statement.input_tokens.length,
      output_tokens: transaction.statement.output_tokens.length, signers: transaction.statement.signers,
      output: { index: output.utxo, storage: { chips: scalar(sourceStorage.chips), mult: scalar(sourceStorage.mult) } },
    },
  };
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: {
  source: ByteString; entry_path: string; workspace: boolean; test_name: string;
} };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, entry_path);
assert.equal(inputs.workspace, false);
assert.ok(inputs.test_name === "execution-only" || inputs.test_name === "transaction");
const executionOnly = inputs.test_name === "execution-only";
const source = Buffer.from(inputs.source.$hex, "hex");
assert.deepEqual(source, pinned("examples/score.star"));
assert.ok(pinned("starstream-proving-runtime/tests/common/mod.rs").includes(
  'pub const SCORE: &str = include_str!("../../../examples/score.star");'));
const peer = Bun.argv[2];
assert.ok(peer === "native-capture" || peer === "guest-projection");
const oracle = Bun.env.STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE;
assert.ok(oracle, "Set STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE to the shared pinned adapter");
const quint = join(repository, "starstream-interleaving-spec/node_modules/.bin/quint");
const version = JSON.parse(pinned("starstream-interleaving-spec/package.json").toString()).devDependencies["@informalsystems/quint"];
assert.equal(command([quint, "--version"]).toString().trim(), version);
const guest = peer === "guest-projection" ? await projectGuest(inputs.source, executionOnly) : undefined;
const request = guest ? { instances: guest.instances } : { source: source.toString() };
const scratch = await mkdtemp(join(tmpdir(), "starstream-score-quint-"));
try {
  const shim = join(scratch, "quint");
  await Bun.write(shim, Bun.file(join(import.meta.dir, "../token-replay/minted-quint/capture-quint.ts")));
  await chmod(shim, 0o700);
  const itf = join(scratch, "replay.json");
  const args = executionOnly ? [oracle, peer, "--execution-only"] : [oracle, peer];
  const result = command(args, {
    stdin: Buffer.from(stringifyInterleaverJson({ ...request, quint: shim })),
    env: { ...Bun.env, STARSTREAM_MINT_QUINT: quint, STARSTREAM_MINT_ITF: itf },
  });
  const observation = observe(parseInterleaverJson(result.toString()), await Bun.file(itf).json(), executionOnly, guest);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: stringifyInterleaverJson(observation) }, readings: [] }));
} finally {
  await rm(scratch, { recursive: true, force: true });
}
