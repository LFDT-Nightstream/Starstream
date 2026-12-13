import { join } from "node:path";
import { decodeEventAmount } from "./application-event";
import { parseInterleaverJson } from "./interleave";

type Reference = { transaction: string | null; index: number };
type Loaded = { contract: number[]; reference: Reference; count: number | bigint };
type Output = { contract: number[]; instance: string; input: number | null; count: number | bigint; methods: (number | bigint)[][] };
type Application = { abi_name: string; name: string; params: string };
type InputCount = [index: number, count: number | bigint];
type Guest = { outcome: "rejected-input"; reason: string } | {
  outcome: "trapped";
  reason: string;
  buffered_events: Application[];
  reloaded_inputs: InputCount[];
} | {
  outcome: "returned";
  inputs: Reference[];
  outputs: Output[];
  application_events: Application[];
};
type TraceStep = { event: string; arguments?: (number | bigint)[]; result?: (number | bigint)[] };
type CapturedTrace = {
  outcome: "captured";
  coordinator_processes: number[];
  utxo_processes: number[];
  token_processes: number[];
  instances: TraceStep[][];
  steps: unknown[];
  statement: { inputs: { methods: unknown[] }[]; input_tokens: { owner: number }[] };
};
type NativeCapture = {
  cells: {
    loaded_inputs: Loaded[];
    guest: Guest;
    trace: CapturedTrace | { outcome: "unavailable"; reason: string };
  };
};

const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
    join(import.meta.dir, "native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");

export function counterRoot(count: number, initial: number) {
  const result = Bun.spawnSync([oracle, "--counter-root"], {
    stdin: Buffer.from(JSON.stringify({ protocol: "kink-implementation/6", inputs: [count, initial] })),
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  return parseInterleaverJson(result.stdout.toString());
}

export function captureNativeTransaction(request: ArrayBuffer): NativeCapture {
  const captured = Bun.spawnSync([oracle], { stdin: Buffer.from(request), stdout: "pipe", stderr: "pipe" });
  if (captured.exitCode !== 0) throw new Error(captured.stderr.toString());
  return parseInterleaverJson(captured.stdout.toString());
}

function genesisIndex(reference: Reference): number {
  if (reference.transaction !== null) throw new Error("Expected a genesis reference in the handoff fixture");
  return reference.index;
}

function continued(output: Output) {
  if (output.input === null) throw new Error("Expected lineage for the surviving fixture UTXO");
  return { Continued: { input: output.input, count: output.count, methods: output.methods } };
}

function observedInput([index, count]: InputCount) {
  return { Loaded: { index, count } };
}

function applicationEvent(event: Application) {
  return { Application: { abi: event.abi_name, name: event.name, amount: decodeEventAmount(event.params) } };
}

function scalarI64(root: (number | bigint)[] | undefined): bigint {
  if (!root || root.length !== 4 || root[2] !== 0 || root[3] !== 0) {
    throw new Error("Expected the fixture's single i64 represented in two commitment limbs");
  }
  return BigInt.asIntN(64, BigInt(root[0]) | (BigInt(root[1]) << 32n));
}

function importedCalls(trace: CapturedTrace) {
  return trace.coordinator_processes.slice(1).map((process) => {
    const steps = trace.instances[process];
    const enter = steps[0];
    const returned = steps.at(-1);
    if (enter?.event !== "enter_call" || returned?.event !== "return") {
      throw new Error("Native imported fixture instance did not enter and return");
    }
    return { Call: { argument: scalarI64(enter.arguments), result: scalarI64(returned.result) } };
  });
}

if (import.meta.main) {
  const { cells: { loaded_inputs, guest, trace } } = captureNativeTransaction(await Bun.stdin.arrayBuffer());
  const projectedGuest = guest.outcome === "rejected-input" ? { Rejected: { reason: guest.reason } }
    : guest.outcome === "trapped" ? { Trapped: {
      buffered_events: guest.buffered_events.map(applicationEvent),
      reloaded_inputs: guest.reloaded_inputs.map(observedInput),
    } } : {
    Returned: {
      inputs: guest.inputs.map(genesisIndex),
      outputs: guest.outputs.map(continued),
      events: guest.application_events.map(applicationEvent),
    },
  };
  const projectedTrace = trace.outcome === "unavailable"
    ? { Unavailable: { reason: trace.reason } }
    : { Captured: {
      instances: trace.instances.map((instance) => instance.map((step) => step.event)),
      coordinators: trace.coordinator_processes,
      utxos: trace.utxo_processes,
      calls: importedCalls(trace),
    } };
  console.log(JSON.stringify({
    end: "final",
    cells: {
      loaded_inputs: loaded_inputs.map(({ reference, count }) => ({ Loaded: { index: genesisIndex(reference), count } })),
      guest: projectedGuest,
      trace: projectedTrace,
    },
    readings: [],
  }, (_key, value) => typeof value === "bigint" ? JSON.rawJSON(value.toString()) : value));
}
