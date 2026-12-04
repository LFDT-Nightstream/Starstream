import assert from "node:assert/strict";
import { join } from "node:path";
import { invokeExport } from "../../../interpret/run";
import { packageDirectory } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { projectFreshUtxo } from "../handoffs/fresh-utxo-replay";
import {
  capturedCheckpoint, checkpointOf, guestTrace, logicalReplayEncoding, observeSnapshot, type ByteString, type Snapshot,
} from "../handoffs/guest-transaction";
import { parseInterleaverJson, projectInstanceObservations, runInterleaver, stringifyInterleaverJson, type Root, type Step } from "../handoffs/interleave";
import { assembleLedgerTransaction, runLedger, type TransactionReference } from "../handoffs/ledger-client";
import { pinnedRevision, repository } from "../score-runtime/fixture";

const entry = "main.star";
const selector = "coordination_script_transactions_prove_and_verify";
const interleaver = Bun.env.STARSTREAM_SCORE_INTERLEAVER ?? join(packageDirectory, "target/debug/starstream-native-oracle");

function digest(value: unknown): ByteString {
  return { $hex: new Bun.CryptoHasher("sha256").update(stringifyInterleaverJson(value)).digest("hex") };
}

function methodHex(method: readonly number[]) {
  assert.equal(method.length, 8);
  return [0, 2, 4, 6].map(index =>
    method[index + 1].toString(16).padStart(8, "0") + method[index].toString(16).padStart(8, "0")).join("");
}

type Transaction = ReturnType<typeof assembleLedgerTransaction>;
type Replay = { steps: Step[]; statement: {
  inputs: { methods: number[][]; storage: Root }[];
  outputs: { utxo: number; methods: number[][]; storage: Root }[];
} };

function facts(transaction: Transaction, replay: Replay, processes: number, argument: unknown) {
  const [output] = transaction.outputs;
  const [published] = replay.statement.outputs;
  assert.equal(transaction.outputs.length, 1);
  assert.equal(replay.statement.outputs.length, 1);
  assert.ok(typeof argument === "number");
  const calls = replay.steps.filter(step => step.event === "call_method");
  assert.equal(calls.length, 1);
  assert.deepEqual(published.methods, [calls[0].method]);
  const methods = output.Snapshot.methods;
  const storedMethods = Array.isArray(methods) ? methods : methods.$set;
  assert.equal(storedMethods.length, 1);
  const [stored] = storedMethods;
  const { first, second, third, fourth } = parseInterleaverJson(stringifyInterleaverJson(stored)).Hash;
  const words = [first, second, third, fourth].map(word => BigInt(word).toString(16).padStart(16, "0"));
  const method = methodHex(calls[0].method);
  assert.equal(method, words.join(""));
  return {
    inputs: transaction.inputs.length, output_previous_input: output.Snapshot.input === "New" ? null : output.Snapshot.input.Continued.index,
    method, method_argument: argument, events: transaction.events.length, processes,
    statement_inputs: replay.statement.inputs.length, statement_output: published.utxo,
  };
}

async function observeGuest(source: ByteString) {
  const graph = await loadFixtureGraph({ source, entry_path: entry, workspace: false, fixture_sources: [], fixture_paths: [] });
  const artifact = elaborateGraph(graph);
  const contract = digest(artifact);
  const initial = invokeExport(artifact, { contract: entry, name: "example", arguments: [] });
  const created = capturedCheckpoint(initial);
  const instance = created.checkpoint.resource.Declared.name;
  const saved = observeSnapshot(created.checkpoint, contract, instance);
  const creation = assembleLedgerTransaction([], [{ Observed: { handle: created.handle, snapshot: saved } }]);
  const createdDigest = digest(creation);
  const reference: TransactionReference = { Transaction: { digest: createdDigest, index: 0 } };
  const encoding = logicalReplayEncoding();
  const creationEvents = guestTrace(initial);
  assert.deepEqual(creationEvents.application_events, []);
  const fresh = projectFreshUtxo(creationEvents.instance_events, created.handle, created.checkpoint, false, encoding);
  const creationReplay: Replay = runInterleaver(interleaver, { instances: fresh.instances, input_methods: [] }, false);
  assert.equal(fresh.calls[0]?.arguments.length, 1);
  assert.deepEqual(created.checkpoint.storage, {});

  const prepared = runLedger({ Prepare: { inputs: [{ Input: { reference, contract, instance } }] } },
    { transactions: [[createdDigest, creation.outputs]] });
  assert.equal(prepared.class, "finished", prepared.reason);
  const result = prepared.cells.result as { Prepared?: { inputs: { Loaded: { reference: TransactionReference; snapshot: Snapshot } }[] } };
  assert.equal(result.Prepared?.inputs.length, 1);
  const { Loaded } = result.Prepared!.inputs[0];
  assert.deepEqual(Loaded.reference, reference);
  const { methods: _, ...checkpoint } = checkpointOf(Loaded.snapshot);
  const handle = 0;
  const spent = invokeExport(artifact, {
    contract: entry, name: "again", arguments: [{ Handle: { id: handle, resource: checkpoint.resource } }],
    hydrated: [{ Snapshot: { id: handle, ...checkpoint } }],
  });
  const continued = capturedCheckpoint(spent);
  assert.equal(continued.handle, handle);
  assert.deepEqual(continued.checkpoint.storage, checkpoint.storage);
  const restored = observeSnapshot(continued.checkpoint, contract, instance);
  const continuation = assembleLedgerTransaction([{ Hydrated: { ...Loaded, handle } }], [{ Observed: { handle, snapshot: restored } }]);
  const continuedEvents = guestTrace(spent);
  assert.deepEqual(continuedEvents.application_events, []);
  const calls = continuedEvents.instance_events.flatMap(event => "Call" in event ? [event.Call] : []);
  assert.equal(calls.length, 1);
  assert.equal(calls[0].arguments.length, 1);
  assert.deepEqual(calls[0].callee, { Utxo: { id: handle } });
  const projected = projectInstanceObservations(continuedEvents.instance_events, encoding);
  if (!("instances" in projected)) throw new Error(projected.unavailable);
  const continuationReplay: Replay = runInterleaver(interleaver, projected, false);
  const [input] = continuationReplay.statement.inputs;
  const [original] = creationReplay.statement.outputs;
  assert.deepEqual(input, { storage: original.storage, methods: original.methods });
  const originalOutput = creation.outputs[0].Snapshot;
  const continuedOutput = continuation.outputs[0].Snapshot;
  if (Bun.argv.includes("--detail")) console.error(stringifyInterleaverJson({
    created_digest: createdDigest.$hex, contract: contract.$hex, export: instance,
    creation_statement: creationReplay.statement, continuation_statement: continuationReplay.statement,
    original_storage: originalOutput.storage.$hex, continued_storage: continuedOutput.storage.$hex,
  }));
  return {
    creation: facts(creation, creationReplay, fresh.instances.length, fresh.calls[0].arguments[0]),
    continuation: facts(continuation, continuationReplay, projected.instances.length, calls[0].arguments[0]),
    link: {
      reference_index: Loaded.reference.Transaction.index,
      consumes_original: JSON.stringify(continuation.inputs) === JSON.stringify([reference]),
      same_export: originalOutput.instance === continuedOutput.instance && originalOutput.contract.$hex === continuedOutput.contract.$hex,
      same_methods: stringifyInterleaverJson(originalOutput.methods) === stringifyInterleaverJson(continuedOutput.methods),
    },
  };
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: {
  source: ByteString; entry_path: string; test_name: string;
} };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, entry);
assert.equal(inputs.test_name, selector);
const pin = await pinnedRevision();
const harness = Bun.spawnSync(["git", "show", `${pin}:starstream-ledger/tests/proving.rs`], { cwd: repository });
assert.equal(harness.exitCode, 0, harness.stderr.toString());
const literal = harness.stdout.toString().match(
  /async fn coordination_script_transactions_prove_and_verify\(\)[\s\S]*?common::compile_contract\(\s*("(?:[^"\\]|\\.)*"),/,
)?.[1];
assert.ok(literal, "Expected the pinned coordination source literal");
const source = Buffer.from(inputs.source.$hex, "hex");
assert.deepEqual(source, Buffer.from(literal.slice(1, -1)));
let observation: unknown;
if (Bun.argv.includes("--native")) {
  const oracle = Bun.env.STARSTREAM_LEDGER_COORDINATION_ORACLE ??
    join(import.meta.dir, "../handoffs/native-ledger-oracle/target/debug/starstream-pinned-ledger-coordination-oracle");
  const args = Bun.argv.includes("--detail") ? [oracle, "--detail"] : [oracle];
  const result = Bun.spawnSync(args, { stdin: source });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  if (Bun.argv.includes("--detail")) console.error(result.stderr.toString().trimEnd());
  observation = JSON.parse(result.stdout.toString());
} else {
  observation = await observeGuest(inputs.source);
}
const comparable = JSON.stringify(observation, (_key, value) =>
  value !== null && typeof value === "object" && !Array.isArray(value)
    ? Object.fromEntries(Object.entries(value).sort(([left], [right]) => left.localeCompare(right))) : value);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: comparable }, readings: [] }));
