import assert from "node:assert/strict";
import { join } from "node:path";
import { invokeExport } from "../../../interpret/run";
import { packageDirectory, runDefinition } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { componentEventName } from "../../../typed-ast/event";
import { encodeUnsignedEventAmount } from "../handoffs/application-event";
import { capturedCheckpoint, checkpointOf, guestOutcome, guestTrace, observeSnapshot, type ByteString, type Snapshot } from "../handoffs/guest-transaction";
import { assembleLedgerTransaction, runLedger, type TransactionReference } from "../handoffs/ledger-client";
import { pinnedRevision, repository } from "../score-runtime/fixture";

const entry = "authorized-amount.star";
const oracle = Bun.env.STARSTREAM_LEDGER_AUTHORIZATION_ORACLE ??
  join(import.meta.dir, "../handoffs/native-ledger-oracle/target/debug/starstream-pinned-ledger-authorization-oracle");
const interleaver = join(packageDirectory, "../starstream-interleaving-krs/Cargo.toml");

async function pinnedSource() {
  const pin = await pinnedRevision();
  const result = Bun.spawnSync(["git", "show", `${pin}:starstream-ledger/tests/proving.rs`], { cwd: repository });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const match = result.stdout.toString().match(/async fn authorized_amount_workflow[\s\S]*?r#"([\s\S]*?)"#,/);
  assert.ok(match, "Expected the source literal in authorized_amount_workflow");
  return match[1];
}

function identity(value: unknown): ByteString {
  return { $hex: new Bun.CryptoHasher("sha256").update(JSON.stringify(value)).digest("hex") };
}

function finalizedOutputs(spent: ReturnType<typeof invokeExport>, handles: number[]) {
  const guest = spent.cells.guest as { k: { $seq: unknown[] }; effect_scopes: unknown[] };
  assert.deepEqual(guest.k.$seq, []);
  assert.deepEqual(guest.effect_scopes, []);
  const program = { Scan: { phase: "Running", call_stack_empty: true, abi_read_remaining: 0, output_cursor: 0,
    next_utxo_id: handles.length, allocations: handles.map(slot => ({ Consumed: { slot, getter: "Absent" } })) } };
  const scan = runDefinition("starstream-interleaving-krs", "utxo-scan", "--manifest-path", interleaver,
    "--input", `PGM=${JSON.stringify(program)}`);
  const result = scan.cells.result as { Advanced?: { output_cursor: number; observations: Record<string, unknown>[] } };
  assert.equal(scan.class, "finished", scan.reason);
  assert.equal(result.Advanced?.output_cursor, handles.length);
  return result.Advanced!.observations.filter(observation => "GetStorage" in observation).length;
}

async function observeGuest(source: ByteString) {
  const graph = await loadFixtureGraph({ source, entry_path: entry, workspace: false, fixture_paths: [], fixture_sources: [] });
  const artifact = elaborateGraph(graph);
  const contract = identity(artifact);
  const created = invokeExport(artifact, { contract: entry, name: "create", arguments: [] });
  const { checkpoint, handle: creationHandle } = capturedCheckpoint(created);
  const instance = checkpoint.resource.Declared.name;
  const snapshot = observeSnapshot(checkpoint, contract, instance);
  const creation = assembleLedgerTransaction([], [{ Observed: { handle: creationHandle, snapshot } }]);
  const digest = identity(creation);
  const reference = { Transaction: { digest, index: 0 } };
  const preparation = runLedger({ Prepare: { inputs: [{ Input: { reference, contract, instance } }] } },
    { transactions: [[digest, creation.outputs]] });
  const result = preparation.cells.result as { Prepared?: { inputs: { Loaded: { reference: TransactionReference; snapshot: Snapshot } }[] } };
  assert.equal(preparation.class, "finished", preparation.reason);
  assert.equal(result.Prepared?.inputs.length, 1);
  const { Loaded } = result.Prepared!.inputs[0];
  const { methods: _, ...restored } = checkpointOf(Loaded.snapshot);
  const handle = 0;
  const invocation = {
    contract: entry, arguments: [{ Handle: { id: handle, resource: restored.resource } }],
    hydrated: [{ Snapshot: { id: handle, ...restored } }],
  };
  const denied = invokeExport(artifact, { ...invocation, name: "denied" });
  assert.deepEqual(guestOutcome(denied), { Trapped: { kind: "unhandled-effect" } });
  const denial = guestTrace(denied);
  assert.deepEqual(denial.application_events, []);
  const raised = denial.instance_events.find(event => "RaiseEffect" in event) as
    { RaiseEffect?: { effect?: { Abi?: { abi: string; name: string } }; arguments: unknown[] } } | undefined;
  const effect = raised?.RaiseEffect?.effect?.Abi;
  assert.ok(effect, "Expected the denied transaction's actual effect identity");
  const effectArguments = raised?.RaiseEffect?.arguments;
  assert.equal(effectArguments?.length, 1);

  const spent = invokeExport(artifact, { ...invocation, name: "spend" });
  const outcome = guestOutcome(spent);
  assert.ok("Returned" in outcome);
  const outputs = Object.entries(outcome.Returned.resources).flatMap(([id, state]) => "Live" in state
    ? [{ Observed: { handle: Number(id), snapshot: observeSnapshot(state.Live, contract, instance) } }] : []);
  const retired = Object.entries(outcome.Returned.resources).flatMap(([id, state]) => "Retired" in state ? [Number(id)] : []);
  assert.deepEqual(retired, [handle]);
  assert.deepEqual(outputs, []);
  const trace = guestTrace(spent);
  assert.equal(trace.application_events.length, 1);
  const { declaration, values } = trace.application_events[0].Emit;
  assert.equal(values.length, 1);
  const [argument] = values;
  assert.ok(typeof argument === "number" || typeof argument === "bigint");
  assert.ok(trace.instance_events.some(event => "ReturnEffect" in event));
  const event = { Event: { ...componentEventName(declaration), payload: { $hex: encodeUnsignedEventAmount(argument) } } };
  const transaction = assembleLedgerTransaction([{ Hydrated: { ...Loaded, handle } }], outputs, [event]);
  assert.equal(transaction.events.length, 1);
  const { abi, name, payload } = transaction.events[0].Event;
  return {
    creation: { inputs: creation.inputs.length, outputs: creation.outputs.length,
      balance: restored.storage.balance, owner: restored.storage.owner },
    denied: { effect: `${effect.abi}::${effect.name}`, owner: effectArguments![0] },
    spend: { consumes_original: JSON.stringify(transaction.inputs) === JSON.stringify([reference]),
      outputs: transaction.outputs.length, statement_outputs: finalizedOutputs(spent, retired),
      abi, name, argument, payload: payload.$hex },
  };
}

const source = await pinnedSource();
if (Bun.argv.includes("--materialize")) {
  await Bun.write(join(import.meta.dir, entry), source);
} else {
  const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: { source: ByteString; entry_path: string } };
  assert.equal(protocol, "kink-implementation/6");
  assert.equal(inputs.entry_path, entry);
  const original = Buffer.from(inputs.source.$hex, "hex");
  assert.equal(original.toString(), source);
  let observation: unknown;
  if (Bun.argv.includes("--native")) {
    const result = Bun.spawnSync([oracle], { stdin: original });
    assert.equal(result.exitCode, 0, result.stderr.toString());
    observation = JSON.parse(result.stdout.toString());
  } else {
    observation = await observeGuest(inputs.source);
  }
  const comparable = JSON.stringify(observation, (_key, value) =>
    value !== null && typeof value === "object" && !Array.isArray(value)
      ? Object.fromEntries(Object.entries(value).sort(([left], [right]) => left.localeCompare(right))) : value);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: comparable }, readings: [] }));
}
