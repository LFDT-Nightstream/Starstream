import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { invokeExport } from "../../../interpret/run";
import catalog from "../../../typecheck/kink/catalog-cases/name-resolution__wit-packages__calls-named-cardano-and-ledger.catalog.json";
import { elaborateGraph } from "../../../typecheck/run";
import { componentEventName } from "../../../typed-ast/event";
import { decodeEventAmount, encodeEventAmount } from "./application-event";
import { projectInstanceObservations, runInterleaver } from "./interleave";
import { capturedCheckpoint, checkpointOf, guestOutcome, guestTrace, logicalReplayEncoding, observeSnapshot, type ByteString, type Checkpoint, type RuntimeTrace, type Snapshot } from "./guest-transaction";
import { runLedger } from "./ledger-client";

export type Input = WorkspaceFixture & {
  fixture_arguments: [number, number, number];
  fixture_bad_export?: boolean;
};
type Reference = { Genesis: { index: number } };
type Event = { Event: { abi: string; name: string; payload: ByteString } };
type Prepared = { Prepared?: { inputs: { Loaded: { reference: Reference; snapshot: Snapshot } }[] }; Rejected?: { reason: string } };

const nativeOracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");

function runGuest(artifact: unknown, entry: string, name: string, args: readonly unknown[], snapshots: unknown[] = []) {
  return invokeExport(artifact, { contract: entry, name, arguments: [...args], hydrated: snapshots });
}

function exactInteger(value: unknown): bigint {
  return BigInt(typeof value === "string" ? value : JSON.stringify(value));
}

export function ledgerMethodWords(methods: Snapshot["Snapshot"]["methods"]) {
  const hashes = Array.isArray(methods) ? methods : methods.$set;
  const words = hashes.map(({ Hash }) => [Hash.first, Hash.second, Hash.third, Hash.fourth].map(exactInteger));
  words.sort((left, right) => {
    for (let index = 0; index < left.length; index++) {
      if (left[index] !== right[index]) return left[index] < right[index] ? -1 : 1;
    }
    return 0;
  });
  return words.map((method) => method.map((word) => JSON.rawJSON(word.toString())));
}

function countOf(checkpoint: Checkpoint): number {
  const count = checkpoint.storage.count;
  if (typeof count !== "number") throw new Error("Fixture checkpoint has no count field");
  return count;
}

function genesis(index: number): Reference {
  return { Genesis: { index } };
}

function fixtureEvents(trace: RuntimeTrace): Event[] {
  return trace.application_events.map(({ Emit: { declaration, values } }) => {
    const [amount] = values;
    if (values.length !== 1 || typeof amount !== "number" || !Number.isSafeInteger(amount)) throw new Error("Expected one fixture i64 event argument");
    return { Event: {
      ...componentEventName(declaration), payload: { $hex: encodeEventAmount(amount) },
    } };
  });
}

function applicationEvents(events: Event[]) {
  return events.map(({ Event: { abi, name, payload } }) => ({
    Application: { abi, name, amount: JSON.rawJSON(decodeEventAmount(payload.$hex).toString()) },
  }));
}

function traceProjection(trace: RuntimeTrace, projected: ReturnType<typeof projectInstanceObservations>) {
  if ("unavailable" in projected) return { Unavailable: { reason: projected.unavailable } };
  const interleaved = runInterleaver(nativeOracle, projected, false);
  const calls = trace.instance_events.flatMap((event) => {
    if (!("Call" in event) || !("Coordinator" in event.Call.callee)) return [];
    const id = event.Call.callee.Coordinator.id;
    const returned = trace.instance_events.find((item) =>
      "Return" in item && "Coordinator" in item.Return.process && item.Return.process.Coordinator.id === id);
    if (!returned || !("Return" in returned) || event.Call.arguments.length !== 1) {
      throw new Error(`Guest coordinator ${id} did not make a scalar round trip`);
    }
    return [{ Call: { argument: event.Call.arguments[0], result: returned.Return.value } }];
  });
  return { Captured: {
    instances: projected.instances.map((instance) => instance.map((step) => step.event)),
    coordinators: interleaved.coordinators,
    utxos: interleaved.utxos,
    calls,
  } };
}

export async function captureGuest(inputs: Input, replies: readonly unknown[] = []) {
  const prepared = await prepareGuest(inputs);
  return prepared.kind === "ready" ? prepared.execute(replies) : prepared;
}

export async function prepareGuest(inputs: Input) {
  const [seed, ...initial] = inputs.fixture_arguments;
  const artifact = elaborateGraph(await loadFixtureGraph(inputs), catalog);
  // The interpreter owns this checkpoint encoding and its artifact identity.
  const contract = { $hex: new Bun.CryptoHasher("sha256").update(JSON.stringify(artifact)).digest("hex") };
  const instance = "counter";
  const stock = initial.map((count, index) => observeSnapshot(
    capturedCheckpoint(runGuest(artifact, inputs.entry_path, "setup", [count])).checkpoint,
    contract, inputs.fixture_bad_export && index === 0 ? "missing-counter" : instance,
  ));
  const choices = stock.map((_, index) => ({ Input: { reference: genesis(index), contract, instance } }));
  const plan = runLedger({ Prepare: { inputs: choices } }, { genesis: stock });
  const loadedInputs = stock.map((snapshot, index) => ({ Loaded: { index, count: countOf(checkpointOf(snapshot)) } }));
  const prepared = plan.cells?.result as Prepared;
  if (!prepared?.Prepared) {
    const reason = prepared?.Rejected?.reason ?? plan.reason;
    if (!inputs.fixture_bad_export || plan.class !== "refused" || reason !== "input-resource-mismatch") {
      throw new Error(`Ledger preparation failed (${plan.reason ?? plan.class})`);
    }
    return { kind: "rejected" as const, cells: { loaded_inputs: loadedInputs, guest: { Rejected: { reason: "input-resource-export" } },
      trace: { Unavailable: { reason: "input was rejected before root invocation" } } } };
  }

  const hydrated = prepared.Prepared.inputs.map(({ Loaded: { reference, snapshot } }, index) => ({
    reference, snapshot, handle: index + 1, checkpoint: checkpointOf(snapshot),
  }));
  const args = [seed, ...hydrated.map(({ handle, checkpoint }) => ({ Handle: { id: handle, resource: checkpoint.resource } }))];
  const snapshots = hydrated.map(({ handle, checkpoint: { methods: _, ...state } }) => ({
    Snapshot: { id: handle, ...state },
  }));
  const invoke = (images = snapshots, replies: readonly unknown[] = []) =>
    invokeExport(artifact, { contract: inputs.entry_path, name: "run", arguments: args, hydrated: images, replies });

  function execute(replies: readonly unknown[] = []) {
    const end = invoke(snapshots, replies);
    const outcome = guestOutcome(end);
    const bindings = hydrated.map(({ reference, handle, snapshot }) => ({ Hydrated: { reference, handle, snapshot } }));
    if ("Trapped" in outcome) {
      const stopped = runLedger({ Assemble: { inputs: bindings, outcome } });
      if (!(stopped.cells.result as { Trapped?: object })?.Trapped) throw new Error("A trapped guest must stop transaction assembly");
      const trace = guestTrace(end);
      const previous = new Map(hydrated.map(({ handle, checkpoint }) => [handle, countOf(checkpoint)]));
      if (!trace.instance_events.some((event) => "Write" in event && event.Write.field === "count" &&
          previous.has(event.Write.handle) && event.Write.value !== previous.get(event.Write.handle))) {
        throw new Error("Expected a changed loaded Counter.count before the trap");
      }
      const reload = runLedger({ Prepare: { inputs: choices } }, { genesis: stock });
      const reloaded = (reload.cells.result as Prepared)?.Prepared;
      if (!reloaded) throw new Error("Failed to resolve the inputs after a trapped invocation");
      const reloaded_inputs = reloaded.inputs.map(({ Loaded: { reference, snapshot } }) => ({
        Loaded: { index: reference.Genesis.index, count: countOf(checkpointOf(snapshot)) },
      }));
      return { kind: "trapped" as const, trace, stock, cells: { loaded_inputs: loadedInputs, guest: { Trapped: {
        buffered_events: applicationEvents(fixtureEvents(trace)),
        reloaded_inputs,
      } }, trace: { Unavailable: { reason: "guest trapped" } } } };
    }
    if (!("Returned" in outcome)) throw new Error(`Execution did not return or trap (${end.reason ?? end.class})`);

    const trace = guestTrace(end);
    const projected = projectInstanceObservations(trace.instance_events, logicalReplayEncoding());
    const outputs = Object.entries(outcome.Returned.resources).flatMap(([handle, state]) =>
      "Live" in state ? [{ Observed: { handle: Number(handle), snapshot: observeSnapshot(state.Live, contract, instance) } }] : []);
    const assembled = runLedger({ Assemble: { inputs: bindings, outcome: {
      Returned: { outputs, events: fixtureEvents(trace) },
    } } }, { requiredSigners: projected.required_signers });
    const transaction = (assembled.cells.result as { Assembled?: {
      inputs: Reference[]; outputs: Snapshot[]; events: Event[]; required_signers: unknown[];
    } })?.Assembled;
    if (!transaction) throw new Error(`Ledger assembly failed (${assembled.reason ?? assembled.class})`);
    const returned = {
      inputs: transaction.inputs.map(({ Genesis }) => Genesis.index),
      outputs: transaction.outputs.map((snapshot) => {
        const { input, methods } = snapshot.Snapshot;
        if (input === "New") return { New: { count: countOf(checkpointOf(snapshot)), methods: ledgerMethodWords(methods) } };
        return { Continued: { input: input.Continued.index, count: countOf(checkpointOf(snapshot)),
          methods: ledgerMethodWords(methods) } };
      }),
      events: applicationEvents(transaction.events),
    };
    return {
      kind: "returned" as const, stock, bindings, trace, transaction,
      cells: { loaded_inputs: loadedInputs, trace: traceProjection(trace, projected), guest: { Returned: returned } },
    };
  }
  return { kind: "ready" as const, snapshots, stock, invoke, execute };
}

if (import.meta.main) {
  const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
  if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
  const { cells } = await captureGuest(inputs);
  console.log(JSON.stringify({ end: "final", cells, readings: [] }));
}
