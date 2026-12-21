import assert from "node:assert/strict";
import { chmod, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { ledgerRuntimeBindings } from "../../../../../starstream-ledger-krs/wit-bindings";
import { invokeExport } from "../../../../interpret/run";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { guestOutcome, guestTrace, logicalReplayEncoding, type ByteString } from "../../handoffs/guest-transaction";
import { parseInterleaverJson, stringifyInterleaverJson, type Step } from "../../handoffs/interleave";
import { projectTokenReplay, type TokenState } from "../project-token";

const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const repository = resolve(import.meta.dir, "../../../../../..");
type Inputs = { source: ByteString; entry_path: string; workspace: boolean };
type Boundary = "execution-only" | "transaction";
type Arguments = { mint_amount: number; payment_recipient: number };
type Index = { "#bigint": string };
type Resource = { tag: string; value: Index };
type Checkpoint = {
  tx_phase: { tag: string };
  tx_entry: { tag: string };
  curr: Resource;
  call_stack: unknown[];
  next_utxo_id: Index;
  next_token_id: Index;
  output_cursor: Index;
  outputs_seen: Index;
  token_owners: { "#map": [Resource, Resource][] };
};

function checkedCommand(argv: string[], options: { stdin?: Buffer; env?: Record<string, string | undefined> } = {}) {
  const result = Bun.spawnSync(argv, options);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return result.stdout;
}

function pinned(path: string) {
  return checkedCommand(["git", "-C", repository, "show", `${pin}:${path}`]);
}

function exactMintedPayment(inputs: Inputs) {
  assert.equal(inputs.entry_path, "mint-payment.star");
  assert.equal(inputs.workspace, false);
  const source = Buffer.from(inputs.source.$hex, "hex");
  const payment = pinned("examples/pay_to_public_key.star");
  const harness = pinned("starstream-proving-runtime/tests/runtime_e2e.rs").toString();
  const literal = /^const MINT_PAYMENT: &str = concat!\(\n    include_str!\("\.\.\/\.\.\/examples\/pay_to_public_key\.star"\),\n    r#"\n([\s\S]*?)"#\n\);/m.exec(harness)?.[1];
  assert.ok(literal);
  assert.deepEqual(source, Buffer.concat([payment, Buffer.from("\n" + literal)]));
  return source;
}

async function guestProjection(source: Buffer, boundary: Boundary) {
  const entry_path = "mint-payment.star";
  const graph = await loadFixtureGraph({
    source: { $hex: source.toString("hex") }, entry_path, fixture_paths: [], fixture_sources: [], workspace: true,
  });
  const artifact = elaborateGraph(graph, ledgerRuntimeBindings());
  const end = invokeExport(artifact, { contract: entry_path, name: "mint_payment", arguments: [] });
  const outcome = guestOutcome(end);
  assert.ok(end.class === "finished" && "Returned" in outcome, "Expected the original mint to return");
  const checkpoints = new Map(Object.entries(outcome.Returned.resources).flatMap(([id, state]) =>
    "Live" in state ? [[Number(id), state.Live] as const] : []));
  const guest = end.cells.guest as { resources: { tokens: Record<string, TokenState> } };
  const { instance_events } = guestTrace(end);
  const projected = projectTokenReplay(
    instance_events, checkpoints, guest.resources.tokens, logicalReplayEncoding(), boundary,
  );
  assert.deepEqual([projected.input_methods, projected.input_token_owners, projected.required_signers], [[], [], []]);
  const mints = instance_events.flatMap(event => "TokenMintStarted" in event ? [event.TokenMintStarted] : []);
  const creations = instance_events.flatMap(event => "Create" in event ? [event.Create] : []);
  assert.equal(mints.length, 1);
  assert.equal(creations.length, 1);
  const [mintAmount] = mints[0].arguments;
  const [recipient] = creations[0].arguments as { Record: { fields: unknown[] } }[];
  assert.equal(mints[0].arguments.length, 1);
  assert.equal(creations[0].arguments.length, 1);
  assert.equal(recipient.Record.fields.length, 1);
  const args = { mint_amount: scalar(mintAmount), payment_recipient: scalar(recipient.Record.fields[0]) };
  const states = [...checkpoints.values()];
  assert.equal(states.length, 1);
  const recipientValue = states[0].storage._recipient as { Record: { fields: unknown[] } };
  assert.equal(recipientValue.Record.fields.length, 1);
  const paymentRecipient = scalar(recipientValue.Record.fields[0]);
  return { instances: projected.instances, args, paymentRecipient };
}

function id(resource: Resource, kind: string) {
  assert.equal(resource.tag, kind);
  const value = Number(resource.value["#bigint"]);
  assert.ok(Number.isSafeInteger(value));
  return value;
}

function scalar(value: unknown): number {
  assert.ok(typeof value === "number" && Number.isSafeInteger(value));
  return value;
}

function nativeArgument(words: readonly (number | bigint)[]) {
  assert.deepEqual(words.slice(1), [0, 0, 0]);
  return scalar(words[0]);
}

type TraceStep = Step | { event: "begin_execution" | "upcast" | "finalize_coordinator" |
  "finish_transaction" | "skip_consumed" } | { event: "read_abi"; method: readonly number[] };
type Replay = { states: { state: Checkpoint }[] };
type Transaction = {
  trace: TraceStep[];
  statement: {
    entry: { arguments: readonly number[] };
    inputs: unknown[];
    input_tokens: unknown[];
    outputs: { utxo: number; storage: readonly (number | bigint)[]; methods: readonly number[][] }[];
    output_tokens: { token: number; owner: number; storage: readonly (number | bigint)[] }[];
    signers: unknown[];
  };
  recipient?: number;
};

function commonExecution(steps: TraceStep[], args?: Arguments) {
  const entry = steps[0];
  const returned = steps.at(-1);
  assert.equal(entry.event, "begin_execution");
  assert.ok(returned?.event === "return");
  const mint = steps.find(step => step.event === "mint");
  const constructor = steps.find(step => step.event === "new_utxo");
  assert.ok(mint && "arguments" in mint && constructor && "arguments" in constructor);
  return {
    // Component upcasts are retained in the native replay. The guest
    // projection resolves the corresponding aliases without an explicit step.
    events: steps.filter(({ event }) => event !== "upcast").map(({ event }) => event),
    arguments: args ?? {
      mint_amount: nativeArgument(mint.arguments), payment_recipient: nativeArgument(constructor.arguments),
    },
    result: returned.result,
  };
}

function terminalState(steps: TraceStep[], replay: Replay) {
  assert.equal(replay.states.length, steps.length + 2);
  const initial = replay.states[0].state;
  const afterLastStep = replay.states.at(-2)?.state;
  const terminal = replay.states.at(-1)?.state;
  assert.ok(afterLastStep && terminal);
  assert.equal(initial.tx_phase.tag, "Loading");
  assert.equal(terminal.curr.tag, "Coord");
  assert.deepEqual(terminal.call_stack, []);
  assert.deepEqual(afterLastStep, terminal);
  return {
    state: terminal,
    facts: {
      initial_phase: initial.tx_phase.tag,
      terminal_phase: terminal.tx_phase.tag,
      terminal_coordinator: id(terminal.curr, "Coord"),
      finished_with_empty_call_stack: terminal.call_stack.length === 0,
    },
    resources: {
      allocated: { tokens: terminal.next_token_id["#bigint"], utxos: terminal.next_utxo_id["#bigint"] },
      owners: terminal.token_owners["#map"].map(([token, owner]) =>
        ({ token: id(token, "Token"), utxo: id(owner, "Utxo") })),
    },
  };
}

function executionObservation(steps: TraceStep[], replay: Replay, args?: Arguments) {
  assert.ok(steps.every(({ event }) => !["get_storage", "get_token_storage", "read_abi",
    "skip_consumed", "finalize_coordinator", "finish_transaction"].includes(event)));
  const { state, facts, resources } = terminalState(steps, replay);
  assert.equal(state.tx_entry.tag, "None");
  assert.equal(state.tx_phase.tag, "Running");
  return { mode: "execution-only", ...facts, ...commonExecution(steps, args), ...resources };
}

function transactionObservation({ trace, statement, recipient }: Transaction, replay: Replay,
  guest?: Awaited<ReturnType<typeof guestProjection>>) {
  const { state, facts, resources } = terminalState(trace, replay);
  assert.equal(state.tx_entry.tag, "Some");
  assert.equal(state.tx_phase.tag, "Finished");
  const outputStart = trace.findIndex(step => step.event === "get_storage");
  assert.ok(outputStart > 0);
  const beforeFinalization = replay.states[outputStart].state;
  assert.equal(beforeFinalization.tx_phase.tag, "Running");
  assert.deepEqual(beforeFinalization.call_stack, []);
  const suffix = trace.slice(outputStart);
  const [storage, method, tokenStorage, coordinator, finish] = suffix;
  assert.equal(suffix.length, 5);
  assert.ok(storage.event === "get_storage" && method.event === "read_abi" && tokenStorage.event === "get_token_storage");
  assert.equal(coordinator.event, "finalize_coordinator");
  assert.equal(finish.event, "finish_transaction");
  const [output] = statement.outputs;
  const [token] = statement.output_tokens;
  assert.equal(statement.outputs.length, 1);
  assert.equal(statement.output_tokens.length, 1);
  assert.deepEqual(output.storage, storage.storage);
  assert.deepEqual(output.methods, [method.method]);
  assert.deepEqual(token.storage, tokenStorage.storage);
  const observedOwner = resources.owners.find(owner => owner.token === token.token);
  assert.equal(observedOwner?.utxo, token.owner);
  return {
    mode: "transaction",
    ...facts,
    before_finalization_phase: beforeFinalization.tx_phase.tag,
    ...commonExecution(trace.slice(0, outputStart), guest?.args),
    ...resources,
    finalization: {
      events: suffix.map(({ event }) => event),
      output_cursor: state.output_cursor["#bigint"],
      utxo_outputs_seen: state.outputs_seen["#bigint"],
    },
    statement: {
      entry_arguments: statement.entry.arguments,
      input_utxos: statement.inputs.length,
      input_tokens: statement.input_tokens.length,
      signers: statement.signers,
      utxo: { index: output.utxo, methods: output.methods.length, recipient: scalar(guest?.paymentRecipient ?? recipient) },
      token: { index: token.token, owner: token.owner, interface: tokenStorage.token_type_id, amount: nativeArgument(token.storage) },
    },
  };
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
const mode = Bun.argv[2];
assert.ok(mode === "native-capture" || mode === "guest-projection");
const boundary = Bun.argv[3] ?? "execution-only";
assert.ok(boundary === "execution-only" || boundary === "transaction");
const oracle = Bun.env.STARSTREAM_MINTED_EXECUTION_ORACLE;
assert.ok(oracle, "Set STARSTREAM_MINTED_EXECUTION_ORACLE to the pinned native adapter");
const quint = join(repository, "starstream-interleaving-spec/node_modules/.bin/quint");
const version = JSON.parse(pinned("starstream-interleaving-spec/package.json").toString()).devDependencies["@informalsystems/quint"];
assert.equal(checkedCommand([quint, "--version"]).toString().trim(), version);
const source = exactMintedPayment(inputs);
const guest = mode === "guest-projection" ? await guestProjection(source, boundary) : undefined;
const request = guest ? { instances: guest.instances } : { source: source.toString() };
const scratch = await mkdtemp(join(tmpdir(), "starstream-mint-execution-itf-"));
try {
  const shim = join(scratch, "quint");
  await Bun.write(shim, Bun.file(join(import.meta.dir, "capture-quint.ts")));
  await chmod(shim, 0o700);
  const itf = join(scratch, "execution.json");
  const stdout = checkedCommand([oracle, mode, boundary], {
    stdin: Buffer.from(stringifyInterleaverJson({ ...request, quint: shim })),
    env: { ...Bun.env, STARSTREAM_MINT_QUINT: quint, STARSTREAM_MINT_ITF: itf },
  });
  const observed = parseInterleaverJson(stdout.toString());
  const states = await Bun.file(itf).json() as Replay;
  const result = boundary === "transaction"
    ? transactionObservation(observed, states, guest)
    : executionObservation(observed, states, guest?.args);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: stringifyInterleaverJson(result) }, readings: [] }));
} finally {
  await rm(scratch, { recursive: true, force: true });
}
