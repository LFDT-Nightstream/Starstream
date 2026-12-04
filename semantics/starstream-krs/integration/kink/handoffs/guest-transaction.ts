import { parseExactJson } from "../../../krs-run";
import type { invokeExport } from "../../../interpret/run";
import type { EventDeclaration } from "../../../typed-ast/event";
import { utxoMethodTarget, type Declaration, type InstanceEvent, type Receiver, type ReplayEncoding } from "./interleave";

export type ByteString = { $hex: string };
type Capabilities = "End" | { Method: { name: string; rest: Capabilities } };
export type Checkpoint = {
  resource: Declaration;
  point: number;
  storage: Record<string, unknown>;
  methods: Capabilities;
  arguments: unknown[];
  locals: Record<string, unknown>;
};
type Application = { Emit: { process: Receiver; declaration: EventDeclaration; values: unknown[] } };
export type RuntimeTrace = { instance_events: InstanceEvent[]; application_events: Application[] };
type GuestOutcome =
  | { Returned: { resources: Record<string, { Live: Checkpoint } | { Retired: { resource: Declaration } }> } }
  | { Trapped: { kind: string } }
  | { Refused: { reason: string } };
type MethodHash = { Hash: { first: unknown; second: unknown; third: unknown; fourth: unknown } };
export type Snapshot = { Snapshot: {
  contract: ByteString;
  instance: string;
  methods: { $set: MethodHash[] } | MethodHash[];
  storage: ByteString;
  modules: [];
  input: "New" | { Continued: { index: number } };
  tokens: [];
} };

function methodWords(name: string): bigint[] {
  const digest = Buffer.from(new Bun.CryptoHasher("sha256").update(name.replaceAll("-", "_")).digest());
  return [0, 8, 16, 24].map((offset) => digest.readBigUInt64LE(offset));
}

function logicalIdentity(value: string): ReturnType<ReplayEncoding["target"]> {
  const hash = Buffer.from(new Bun.CryptoHasher("sha256").update(value).digest());
  return [hash.readUInt32LE(0), hash.readUInt32LE(4), hash.readUInt32LE(8), hash.readUInt32LE(12),
    hash.readUInt32LE(16), hash.readUInt32LE(20), hash.readUInt32LE(24), hash.readUInt32LE(28)];
}

export function logicalReplayEncoding(): ReplayEncoding {
  // These labels preserve equality of observed values within a language run.
  // Concrete artifact commitments travel with the native replay separately.
  const labels = new Map<string, number>();
  function label(value: unknown): [number, number, number, number] {
    const key = JSON.stringify(value);
    const id = labels.get(key) ?? labels.size + 1;
    labels.set(key, id);
    return [id, 0, 0, 0];
  }
  return {
    target: (target) => {
      const method = utxoMethodTarget(target);
      if (method) return logicalIdentity(method.name);
      if ("Declared" in target) return logicalIdentity(JSON.stringify(target.Declared));
      throw new Error("Invalid replay target");
    },
    capability: (_resource, name) => logicalIdentity(name),
    arguments: (_target, values) => values.length ? label(values) : [0, 0, 0, 0],
    result: (_type, value) => value === "Unit" ? [0, 0, 0, 0] : label(value),
    storage: (_resource, fields) => label([...fields].sort(([a], [b]) => a.localeCompare(b))),
  };
}

function checkedMethods(available: Capabilities): MethodHash[] {
  const result: MethodHash[] = [];
  while (available !== "End") {
    const [first, second, third, fourth] = methodWords(available.Method.name)
      .map((word) => JSON.rawJSON(word.toString()));
    result.push({ Hash: { first, second, third, fourth } });
    available = available.Method.rest;
  }
  return result;
}

function asBytes(encoded: string): ByteString {
  return { $hex: Buffer.from(encoded, "utf8").toString("hex") };
}

export function observeSnapshot(checkpoint: Checkpoint, contract: ByteString, instance: string): Snapshot {
  return { Snapshot: {
    contract,
    instance,
    methods: { $set: checkedMethods(checkpoint.methods) },
    storage: asBytes(JSON.stringify(checkpoint)),
    modules: [],
    input: "New",
    tokens: [],
  } };
}

export function checkpointOf(snapshot: Snapshot): Checkpoint {
  return parseExactJson(Buffer.from(snapshot.Snapshot.storage.$hex, "hex").toString("utf8")) as Checkpoint;
}

export function guestOutcome(end: ReturnType<typeof invokeExport>): GuestOutcome {
  const outcome = end.cells.guest_outcome as GuestOutcome | undefined;
  if (!outcome) throw new Error(`Guest did not produce an outcome (${end.reason ?? end.class})`);
  return outcome;
}

export function capturedCheckpoint(end: ReturnType<typeof invokeExport>) {
  const outcome = guestOutcome(end);
  if ("Returned" in outcome) {
    const resources = Object.entries(outcome.Returned.resources);
    if (resources.length === 1) {
      const [id, state] = resources[0];
      if ("Live" in state) return { handle: Number(id), checkpoint: state.Live };
    }
  }
  throw new Error("Setup did not return with one live checkpoint");
}

export function guestTrace(end: ReturnType<typeof invokeExport>): RuntimeTrace {
  const guest = end.cells.guest as { trace?: RuntimeTrace };
  if (!guest.trace) throw new Error("Guest did not expose instance observations");
  return guest.trace;
}
