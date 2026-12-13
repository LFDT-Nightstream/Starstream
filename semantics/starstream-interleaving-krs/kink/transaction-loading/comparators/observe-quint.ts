import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

type WireInt = number | bigint | string;
type ItfInt = { "#bigint": string };
type Resource = { tag: "Coord" | "Utxo" | "Token"; value: ItfInt };
type OptionResource = { tag: "None" } | { tag: "Some"; value: Resource };
type QuintState = {
  tx_phase: { tag: "Loading" | "Running" | "Finished" };
  loaded_input_methods: string[][];
  pending_resources: OptionResource[];
};
type Trace = { states: { state?: QuintState }[] };

type Checkpoint = {
  phase: "Loading" | "Running" | "Finished";
  next_token: WireInt;
  declared_tokens: WireInt;
  input_storage: WireInt[][];
  loaded_methods: WireInt[][][];
};

type LoadingStep =
  | { SetStorage: { checkpoint: { State: Checkpoint }; storage: WireInt[] } }
  | { Preload: { checkpoint: { State: Checkpoint }; method: WireInt[] } }
  | {
    Begin: {
      checkpoint: { State: Checkpoint };
      declared_resource_ids: WireInt[];
      declared_script: WireInt[];
      declared_arguments: WireInt[];
      resource_ids: WireInt[];
      script: WireInt[];
      arguments: WireInt[];
    };
  };

const repository = Bun.env.STARSTREAM_REPOSITORY ?? resolve(import.meta.dir, "../../../../..");
const specDir = join(repository, "starstream-interleaving-spec/spec");
const quint = join(repository, "starstream-interleaving-spec/node_modules/.bin/quint");

function parseExactJson(text: string) {
  return JSON.parse(text, (_key, value, context) =>
    typeof value === "number" && !Number.isSafeInteger(value) && /^-?\d+$/.test(context.source)
      ? BigInt(context.source)
      : value);
}

function stringifyExactJson(value: unknown) {
  return JSON.stringify(value, (_key, item) => typeof item === "bigint" ? JSON.rawJSON(item.toString()) : item);
}

function toBigInt(value: WireInt): bigint {
  if (typeof value === "bigint") return value;
  if (typeof value === "number") {
    assert.ok(Number.isSafeInteger(value));
    return BigInt(value);
  }
  assert.match(value, /^-?\d+$/);
  return BigInt(value);
}

function toSafeNumber(value: WireInt): number {
  const n = Number(toBigInt(value));
  assert.ok(Number.isSafeInteger(n));
  return n;
}

function encodeSelector(words: WireInt[]): string {
  assert.equal(words.length, 8);
  return [1, 0, 3, 2, 5, 4, 7, 6].map(index => {
    const word = toSafeNumber(words[index]!);
    assert.ok(word >= 0 && word <= 0xffff_ffff);
    return word.toString(16).padStart(8, "0");
  }).join("");
}

function decodeSelector(hex: string): number[] {
  assert.match(hex, /^[0-9a-f]{64}$/i);
  const chunks = Array.from({ length: 8 }, (_, index) => Number.parseInt(hex.slice(index * 8, (index + 1) * 8), 16));
  return [1, 0, 3, 2, 5, 4, 7, 6].map(index => chunks[index]!);
}

function quintIntList(words: WireInt[]): string {
  return `List(${words.map(word => toBigInt(word).toString()).join(", ")})`;
}

function quintStr(value: string): string {
  return JSON.stringify(value);
}

function quintMap(entries: string[]): string {
  return `Map(${entries.join(", ")})`;
}

function buildModule(step: LoadingStep): string {
  const checkpoint = "SetStorage" in step
    ? step.SetStorage.checkpoint.State
    : "Preload" in step
    ? step.Preload.checkpoint.State
    : step.Begin.checkpoint.State;

  const declaredTokens = toSafeNumber(checkpoint.declared_tokens);
  assert.ok(declaredTokens >= 0);
  const inputTokens = Array.from({ length: declaredTokens }, () => "{ owner: 0, storage: UNIT_VALUE }");

  const txInputs = checkpoint.input_storage.map(
    storage => `{ storage: ${quintIntList(storage)}, methods: List() }`,
  );

  const loadedHex = checkpoint.loaded_methods.map(slot => slot.map(encodeSelector));
  const loadedInputMethods = loadedHex.map(slot => `List(${slot.map(quintStr).join(", ")})`);
  const utxoLifecycle = loadedHex.map((_, index) => `Utxo(${index}) -> Live`);
  const enabledMethods = loadedHex.map((slot, index) => {
    const unique = [...new Set(slot)];
    return `Utxo(${index}) -> Set(${unique.map(quintStr).join(", ")})`;
  });
  const abiMethodCount = loadedHex.map((slot, index) => `Utxo(${index}) -> ${slot.length}`);
  const abiRegistrations = loadedHex.map(
    (slot, index) => `Utxo(${index}) -> List(${slot.map(quintStr).join(", ")})`,
  );

  const txEntry = "Begin" in step
    ? `Some({ script: ${quintStr(encodeSelector(step.Begin.declared_script))}, arguments: ${quintIntList(step.Begin.declared_arguments)}, resource_ids: ${quintIntList(step.Begin.declared_resource_ids)} })`
    : "None";

  const action = "SetStorage" in step
    ? `set_storage(${quintIntList(step.SetStorage.storage)})`
    : "Preload" in step
    ? `preload_method(${quintStr(encodeSelector(step.Preload.method))})`
    : `begin_execution_resources(${quintStr(encodeSelector(step.Begin.script))}, ${quintIntList(step.Begin.arguments)}, ${quintIntList(step.Begin.resource_ids)})`;

  return `module observe_loading {
  import utils.* from "./utils"
  import starstream.* from "./starstream"

  action init_checkpoint = {
    state' = {
      tx_phase: ${checkpoint.phase},
      tx_entry: ${txEntry},
      input_tokens: List(${inputTokens.join(", ")}),
      tx_inputs: List(${txInputs.join(", ")}),
      loaded_input_methods: List(${loadedInputMethods.join(", ")}),
      next_token_id: ${toBigInt(checkpoint.next_token)},
      next_utxo_id: ${loadedHex.length},
      utxo_lifecycle: ${quintMap(utxoLifecycle)},
      enabled_methods: ${quintMap(enabledMethods)},
      abi_method_count: ${quintMap(abiMethodCount)},
      abi_registrations: ${quintMap(abiRegistrations)},
      ...new_tx
    }
  }

  run probe_enabled = init_checkpoint.then(${action})
  run probe_disabled = init_checkpoint.then(${action}.fail())
}
`;
}

function encodePendingResource(slot: OptionResource): number {
  if (slot.tag === "None") return 0;
  const index = toSafeNumber(slot.value.value["#bigint"]);
  if (slot.value.tag === "Utxo") return index * 4 + 1;
  if (slot.value.tag === "Token") return index * 4 + 2;
  assert.fail(`Unexpected pending resource tag ${slot.value.tag}`);
}

function projectState(state: QuintState) {
  return {
    Advanced: {
      phase: state.tx_phase.tag,
      loaded_methods: state.loaded_input_methods.map(slot => slot.map(decodeSelector)),
      pending_resources: state.pending_resources.map(encodePendingResource),
    },
  };
}

async function observe(step: LoadingStep) {
  const dir = await mkdtemp(join(tmpdir(), "starstream-transaction-loading-"));
  try {
    for (const file of ["starstream.qnt", "utils.qnt"]) {
      await Bun.write(join(dir, file), Bun.file(join(specDir, file)));
    }
    const moduleFile = join(dir, "observe_loading.qnt");
    await Bun.write(moduleFile, buildModule(step));

    const run = Bun.spawnSync([
      quint,
      "test",
      "observe_loading.qnt",
      "--main",
      "observe_loading",
      "--match",
      "^(probe_enabled|probe_disabled)$",
      "--backend=typescript",
      `--out-itf=${join(dir, "{test}.json")}`,
    ], { cwd: dir });

    const output = `${run.stdout.toString()}\n${run.stderr.toString()}`;
    const enabledOk = /\bok\s+probe_enabled\b/.test(output);
    const disabledOk = /\bok\s+probe_disabled\b/.test(output);
    assert.ok(
      enabledOk !== disabledOk,
      `Expected exactly one of probe_enabled/probe_disabled to pass:\n${output}`,
    );

    if (disabledOk) {
      return "Disabled";
    }

    const trace = await Bun.file(join(dir, "probe_enabled.json")).json() as Trace;
    const after = trace.states.at(-1)?.state;
    assert.ok(after, "Expected successor state in Quint ITF trace");
    return projectState(after);
  } finally {
    await rm(dir, { recursive: true, force: true });
  }
}

const request = parseExactJson(await Bun.stdin.text()) as { protocol: string; inputs: { step: LoadingStep } };
assert.equal(request.protocol, "kink-implementation/6");
const result = await observe(request.inputs.step);
console.log(stringifyExactJson({ end: "final", cells: { result }, readings: [] }));
