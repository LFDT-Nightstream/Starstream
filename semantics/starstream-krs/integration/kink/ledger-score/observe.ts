import assert from "node:assert/strict";
import { join } from "node:path";
import { invokeExport } from "../../../interpret/run";
import { packageDirectory } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { componentEventName } from "../../../typed-ast/event";
import { encodeUnsignedEventAmount } from "../handoffs/application-event";
import {
  capturedCheckpoint, checkpointOf, guestOutcome, guestTrace, logicalReplayEncoding, observeSnapshot,
  type ByteString, type RuntimeTrace, type Snapshot,
} from "../handoffs/guest-transaction";
import { projectInstanceObservations, runInterleaver } from "../handoffs/interleave";
import { assembleLedgerTransaction, runLedger, type TransactionReference } from "../handoffs/ledger-client";
import { pinnedRevision, repository, sourceFile } from "../score-runtime/fixture";

const createSelector = "coordination_script_execution_is_checked";
const restoreSelector = "coordination_script_loads_existing_utxo";
const selectorPath = "starstream-ledger/tests/proving.rs";
const interleaver = Bun.env.STARSTREAM_SCORE_INTERLEAVER ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const scoreOracle = Bun.env.STARSTREAM_LEDGER_SCORE_ORACLE ??
  join(import.meta.dir, "../handoffs/native-ledger-oracle/target/debug/starstream-pinned-ledger-score-oracle");

function pinnedFile(pin: string, path: string): string {
  const file = Bun.spawnSync(["git", "show", `${pin}:${path}`], { cwd: repository });
  assert.equal(file.exitCode, 0, file.stderr.toString());
  return file.stdout.toString();
}

async function pinnedInputs(selector: string) {
  const pin = await pinnedRevision();
  const base = pinnedFile(pin, sourceFile);
  if (selector === createSelector) return base;
  assert.equal(selector, restoreSelector);
  const harness = pinnedFile(pin, selectorPath);
  const start = harness.indexOf(`async fn ${restoreSelector}()`);
  assert.ok(start >= 0);
  const pattern = harness.slice(start).match(/common::compile_contract\(&format!\(\s*("(?:[^"\\]|\\.)*"),\s*include_str!\("\.\.\/\.\.\/examples\/score\.star"\)/);
  assert.ok(pattern, "Expected the original Score format string and fixture");
  return (JSON.parse(pattern[1]) as string).replace("{}", base);
}

function instanceCount(trace: RuntimeTrace) {
  const entered = trace.instance_events.flatMap((event) => "Enter" in event ? [JSON.stringify(event.Enter.process)] : []);
  return new Set(entered).size;
}

async function observeGuest(source: string, entry: string, restore: boolean) {
  const graph = await loadFixtureGraph({
    source: { $hex: Buffer.from(source).toString("hex") }, entry_path: entry,
    workspace: false, fixture_paths: [], fixture_sources: [],
  });
  const artifact = elaborateGraph(graph);
  const contract = { $hex: new Bun.CryptoHasher("sha256").update(JSON.stringify(artifact)).digest("hex") };
  const created = invokeExport(artifact, { contract: entry, name: "example", arguments: [] });
  const initial = capturedCheckpoint(created);
  const instance = initial.checkpoint.resource.Declared.name;
  const snapshot = observeSnapshot(initial.checkpoint, contract, instance);
  const observed = guestTrace(created);
  const creation = assembleLedgerTransaction([], [{ Observed: { handle: initial.handle, snapshot } }]);
  const entryObservation = { inputs: creation.inputs.length, outputs: creation.outputs.length, instance_traces: instanceCount(observed) };
  if (!restore) return { creation: entryObservation };

  const digest = { $hex: "00".repeat(32) };
  const reference = { Transaction: { digest, index: 0 } };
  const prepared = runLedger({ Prepare: { inputs: [{ Input: { reference, contract, instance } }] } },
    { transactions: [[digest, creation.outputs]] });
  const result = prepared.cells.result as { Prepared?: { inputs: { Loaded: { reference: TransactionReference; snapshot: Snapshot } }[] } };
  assert.equal(prepared.class, "finished", prepared.reason);
  assert.equal(result.Prepared?.inputs.length, 1);
  const { Loaded } = result.Prepared!.inputs[0];
  const original = checkpointOf(Loaded.snapshot);
  const { methods: _, ...restored } = original;
  const handle = 0;
  const invocation = {
    contract: entry,
    arguments: [{ Handle: { id: handle, resource: original.resource } }],
    hydrated: [{ Snapshot: { id: handle, ...restored } }],
  };
  const updated = invokeExport(artifact, { ...invocation, name: "update" });
  const continued = capturedCheckpoint(updated);
  assert.equal(continued.handle, handle);
  const output = observeSnapshot(continued.checkpoint, contract, instance);
  const tx = assembleLedgerTransaction([{ Hydrated: { ...Loaded, handle } }], [{ Observed: { handle, snapshot: output } }]);
  assert.equal(tx.outputs.length, 1);
  const actual = tx.outputs[0].Snapshot;
  const updateTrace = guestTrace(updated);
  const projected = projectInstanceObservations(updateTrace.instance_events, logicalReplayEncoding());
  if (!("instances" in projected)) throw new Error(projected.unavailable);
  const { statement } = runInterleaver(interleaver, projected, false);
  const update = {
    consumes_original: JSON.stringify(tx.inputs) === JSON.stringify([reference]),
    output_input_index: actual.input === "New" ? null : actual.input.Continued.index,
    storage_changed: JSON.stringify(continued.checkpoint.storage) !== JSON.stringify(original.storage),
    same_methods: JSON.stringify(actual.methods) === JSON.stringify(Loaded.snapshot.Snapshot.methods),
    instance_traces: projected.instances.length,
    statement_inputs: statement.inputs.length,
    statement_outputs: statement.outputs.map((output: { utxo: number }) => output.utxo),
  };
  const ended = invokeExport(artifact, { ...invocation, name: "end" });
  assert.equal(ended.cells.outcome, "completed", ended.reason);
  const retired = guestOutcome(ended);
  assert.ok("Returned" in retired && "Retired" in retired.Returned.resources[handle]);
  const events = guestTrace(ended).application_events;
  assert.equal(events.length, 1);
  const { declaration, values } = events[0].Emit;
  assert.equal(values.length, 1);
  const [argument] = values;
  assert.ok(typeof argument === "number" || typeof argument === "bigint");
  const emitted = { Event: { ...componentEventName(declaration), payload: { $hex: encodeUnsignedEventAmount(argument) } } };
  const finished = assembleLedgerTransaction([{ Hydrated: { ...Loaded, handle } }], [], [emitted]);
  assert.equal(finished.events.length, 1);
  const { abi, name, payload } = finished.events[0].Event;
  return { creation: entryObservation, update, event: { abi, name, argument, payload: payload.$hex } };
}

if (Bun.argv.includes("--materialize")) {
  await Bun.write(join(import.meta.dir, "score-restored.star"), await pinnedInputs(restoreSelector));
} else {
  const { protocol, inputs } = await Bun.stdin.json() as {
    protocol: string; inputs: { source: ByteString; entry_path: string; test_name: string };
  };
  assert.equal(protocol, "kink-implementation/6");
  const source = Buffer.from(inputs.source.$hex, "hex").toString();
  assert.equal(source, await pinnedInputs(inputs.test_name));
  const restore = inputs.test_name === restoreSelector;
  let observation: unknown;
  if (Bun.argv.includes("--native")) {
    const result = Bun.spawnSync([scoreOracle], { stdin: Buffer.from(JSON.stringify({ source, restore })) });
    assert.equal(result.exitCode, 0, result.stderr.toString());
    observation = JSON.parse(result.stdout.toString());
  } else {
    observation = await observeGuest(source, inputs.entry_path, restore);
  }
  const comparable = JSON.stringify(observation, (_key, value) =>
    value !== null && typeof value === "object" && !Array.isArray(value)
      ? Object.fromEntries(Object.entries(value).sort(([left], [right]) => left.localeCompare(right))) : value);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: comparable }, readings: [] }));
}
