import { isDeepStrictEqual } from "node:util";
import { join } from "node:path";
import { ledgerRuntimeBindings } from "../../../../starstream-ledger-krs/wit-bindings";
import { invokeExport } from "../../../interpret/run";
import { packageDirectory } from "../../../krs-run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import {
  capturedCheckpoint, checkpointOf, guestOutcome, guestTrace, logicalReplayEncoding, observeSnapshot,
  type ByteString, type Snapshot,
} from "../handoffs/guest-transaction";
import { parseInterleaverJson, projectInstanceObservations, runInterleaver, stringifyInterleaverJson } from "../handoffs/interleave";
import { runLedger } from "../handoffs/ledger-client";

type TransactionOutput = { Transaction: { digest: ByteString; index: number } };
type Input = { source: ByteString; create_export: string; spend_export: string };
type Assembly = { inputs: TransactionOutput[]; outputs: Snapshot[]; required_signers: unknown[] };

const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const signerOracle = join(import.meta.dir, "../handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");

function identity(term: unknown): ByteString {
  return { $hex: new Bun.CryptoHasher("sha256").update(JSON.stringify(term)).digest("hex") };
}

function assembled(end: ReturnType<typeof runLedger>): Assembly {
  const result = end.cells.result as { Assembled?: Assembly };
  if (end.class !== "finished" || !result?.Assembled) {
    throw new Error(`Ledger assembly failed (${end.reason ?? end.class})`);
  }
  return result.Assembled;
}

function verifySignerBinding(steps: unknown, statement: unknown) {
  const request = { protocol: "kink-implementation/6", inputs: { steps, statement } };
  const replay = Bun.spawnSync([signerOracle, "--verify-signer-binding"], {
    stdin: Buffer.from(stringifyInterleaverJson(request)),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (replay.exitCode !== 0) throw new Error(replay.stderr.toString().trim());
  return parseInterleaverJson(replay.stdout.toString()) as { removed_signer: number | bigint; rejected_step: number };
}

async function observe({ source, create_export, spend_export }: Input) {
  const entry_path = "pay-to-public-key.star";
  const graph = await loadFixtureGraph({ source, entry_path, workspace: true, fixture_paths: [], fixture_sources: [] });
  const artifact = elaborateGraph(graph, ledgerRuntimeBindings());
  const contract = identity(artifact);
  const created = invokeExport(artifact, { contract: entry_path, name: create_export, arguments: [] });
  const { checkpoint, handle: creationHandle } = capturedCheckpoint(created);
  const instance = checkpoint.resource.Declared.name;
  const snapshot = observeSnapshot(checkpoint, contract, instance);
  const creation = assembled(runLedger({ Assemble: { inputs: [], outcome: { Returned: {
    outputs: [{ Observed: { handle: creationHandle, snapshot } }], events: [],
  } } } }));

  // The client reads the output assembled by create through a transaction reference.
  const digest = identity(creation);
  const reference = { Transaction: { digest, index: 0 } };
  const plan = runLedger({ Prepare: { inputs: [{ Input: { reference, contract, instance } }] } },
    { transactions: [[digest, creation.outputs]] });
  const result = plan.cells.result as { Prepared?: { inputs: { Loaded: { reference: TransactionOutput; snapshot: Snapshot } }[] } };
  if (plan.class !== "finished" || result.Prepared?.inputs.length !== 1) {
    throw new Error(`Ledger preparation failed (${plan.reason ?? plan.class})`);
  }
  const { Loaded: input } = result.Prepared.inputs[0];
  const { methods: _, ...restored } = checkpointOf(input.snapshot);
  const handle = 1;
  const spent = invokeExport(artifact, {
    contract: entry_path,
    name: spend_export,
    arguments: [{ Handle: { id: handle, resource: restored.resource } }],
    hydrated: [{ Snapshot: { id: handle, ...restored } }],
    // The ledger acknowledges the call with unit. The key comes from the guest.
    replies: [{ Result: { id: 0, value: "Unit" } }],
  });
  const outcome = guestOutcome(spent);
  if (!("Returned" in outcome)) throw new Error(`Spend did not return (${spent.reason ?? spent.class})`);
  const trace = guestTrace(spent);
  const projected = projectInstanceObservations(trace.instance_events, logicalReplayEncoding());
  if (!("instances" in projected)) throw new Error(projected.unavailable);
  const [root, utxo] = projected.instances;
  if (!utxo.some(({ event }) => event === "assert_signed_by") ||
      root.some(({ event }) => event === "assert_signed_by")) {
    throw new Error("Expected the assertion in the hydrated UTXO trace");
  }

  const outputs = Object.entries(outcome.Returned.resources).flatMap(([id, state]) => "Live" in state
    ? [{ Observed: { handle: Number(id), snapshot: observeSnapshot(state.Live, contract, instance) } }] : []);
  if (trace.application_events.length) throw new Error("Unexpected application event in the signer fixture");
  const bound = [{ Hydrated: { reference: input.reference, handle, snapshot: input.snapshot } }];
  const transaction = assembled(runLedger({ Assemble: { inputs: bound, outcome: { Returned: { outputs, events: [] } } } },
    { requiredSigners: projected.required_signers }));
  const interleaved = runInterleaver(oracle, projected, false);
  const binding = verifySignerBinding(interleaved.steps, interleaved.statement);
  const signers = parseInterleaverJson(JSON.stringify(transaction.required_signers)) as (number | string | bigint)[];
  return {
    consumed_created_output: isDeepStrictEqual(transaction.inputs, [reference]),
    output_count: transaction.outputs.length,
    required_signers: signers.map(BigInt).sort((a, b) => a < b ? -1 : a > b ? 1 : 0),
    statement_signers: interleaved.statement.signers as (number | bigint)[],
    asserted_signers: (interleaved.steps as { event: string; key?: number | bigint }[])
      .flatMap((step) => step.event === "assert_signed_by" ? [step.key] : []),
    ...binding,
  };
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
console.log(stringifyInterleaverJson({ end: "final", cells: await observe(inputs), readings: [] }));
