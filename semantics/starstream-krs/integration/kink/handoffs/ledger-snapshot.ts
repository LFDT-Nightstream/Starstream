import { ok } from "node:assert/strict";

export type Bytes = { $hex: string };
type RawJson = ReturnType<typeof JSON.rawJSON>;
export type WireInt = number | string | { $int: string } | RawJson;
type Words = [string, string, string, string];
type NativeGlobal = { I32: WireInt } | { I64: WireInt } | { F32: WireInt } | { F64: WireInt } | { V128: string };
type NativeModule = {
  memories: number[];
  globals: NativeGlobal[];
  data: { memory_index: number; offset: WireInt; data: string }[];
};
export type Snapshot = {
  digest: string; instance: string; methods: Words[]; storage: string; modules: NativeModule[]; input: number | null;
};

export type OutputReference = { Transaction: { digest: Bytes; index: number } };
type Method = { Hash: { first: WireInt; second: WireInt; third: WireInt; fourth: WireInt } };
type Global = { I32: { value: WireInt } } | { I64: { value: WireInt } } |
  { F32: { bits: WireInt } } | { F64: { bits: WireInt } } | { V128: { bits: Bytes } };
type WasmModule = {
  Snapshot: {
    memories: WireInt[]; globals: Global[];
    data: { Segment: { memory: WireInt; offset: WireInt; bytes: Bytes } }[];
  };
};
export type Output = {
  Snapshot: {
    contract: Bytes; instance: string; methods: Method[] | { $set: Method[] }; storage: Bytes;
    modules: WasmModule[]; input: "New" | { Continued: { index: number } };
  };
};

export const transaction = (digest: string, index = 0): OutputReference => ({ Transaction: { digest: bytes(digest), index } });
/** Digest of the fixture transaction creating the initial outputs. */
export const SETUP = "cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc";
export const setup = (index: number): OutputReference => transaction(SETUP, index);
export function bytes($hex: string): Bytes {
  ok(/^(?:[a-f0-9]{2})*$/.test($hex), "Expected lower-case hex bytes");
  return { $hex };
}

export function decimal(value: WireInt): string {
  if (typeof value === "number") {
    ok(Number.isSafeInteger(value), "Expected an exact safe integer");
    return String(value);
  }
  const text = typeof value === "string" ? value : JSON.isRawJSON(value) ? JSON.stringify(value) : value.$int;
  ok(/^-?(0|[1-9]\d*)$/.test(text), "Expected a decimal integer");
  return text;
}

function quantity(value: WireInt): { $int: string } {
  return { $int: decimal(value) };
}

export const methodSet = (words: Words[]) => words.map((row) => row.join(":")).sort();

function methodInput([first, second, third, fourth]: Words): Method {
  return { Hash: { first: quantity(first), second: quantity(second), third: quantity(third), fourth: quantity(fourth) } };
}

function globalInput(global: NativeGlobal): Global {
  if ("I32" in global) return { I32: { value: quantity(global.I32) } };
  if ("I64" in global) return { I64: { value: quantity(global.I64) } };
  if ("F32" in global) return { F32: { bits: quantity(global.F32) } };
  if ("F64" in global) return { F64: { bits: quantity(global.F64) } };
  return { V128: { bits: bytes(global.V128) } };
}

function globalObservation(global: Global) {
  if ("I32" in global) return { I32: decimal(global.I32.value) };
  if ("I64" in global) return { I64: decimal(global.I64.value) };
  if ("F32" in global) return { F32: decimal(global.F32.bits) };
  if ("F64" in global) return { F64: decimal(global.F64.bits) };
  return { V128: global.V128.bits.$hex };
}

export function encodeSnapshot(snapshot: Snapshot): Output {
  return { Snapshot: {
    contract: bytes(snapshot.digest), instance: snapshot.instance,
    methods: { $set: snapshot.methods.map(methodInput) }, storage: bytes(snapshot.storage),
    modules: snapshot.modules.map((m) => ({ Snapshot: {
      memories: m.memories.map(quantity), globals: m.globals.map(globalInput),
      data: m.data.map((d) => ({ Segment: { memory: quantity(d.memory_index), offset: quantity(d.offset), bytes: bytes(d.data) } })),
    } })),
    input: snapshot.input === null ? "New" : { Continued: { index: snapshot.input } },
  } };
}

export function outputInput({ Snapshot }: Output): Output {
  const methods = Array.isArray(Snapshot.methods) ? Snapshot.methods : Snapshot.methods.$set;
  return { Snapshot: {
    ...Snapshot,
    methods: { $set: methods.map(({ Hash: { first, second, third, fourth } }) =>
      methodInput([decimal(first), decimal(second), decimal(third), decimal(fourth)])) },
    modules: Snapshot.modules.map(({ Snapshot }) => ({ Snapshot: {
      memories: Snapshot.memories.map(quantity),
      globals: Snapshot.globals.map(global => globalInput(globalObservation(global))),
      data: Snapshot.data.map(({ Segment }) => ({ Segment: {
        memory: quantity(Segment.memory), offset: quantity(Segment.offset), bytes: Segment.bytes,
      } })),
    } })),
  } };
}

export function normalizeSnapshot({ Snapshot: snapshot }: Output) {
  const { contract, instance, methods, storage, modules, input } = snapshot;
  const hashes = Array.isArray(methods) ? methods : methods.$set;
  return {
    contract: contract.$hex, instance,
    methods: methodSet(hashes.map(({ Hash: { first, second, third, fourth } }) =>
      [decimal(first), decimal(second), decimal(third), decimal(fourth)])),
    storage: storage.$hex, input: input === "New" ? null : input.Continued.index,
    modules: modules.map(({ Snapshot: { memories, globals, data } }) => ({
      memories: memories.map(decimal), globals: globals.map(globalObservation),
      data: data.map(({ Segment: { memory, offset, bytes } }) =>
        ({ memory: decimal(memory), offset: decimal(offset), bytes: bytes.$hex })),
    })),
  };
}
