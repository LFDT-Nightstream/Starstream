import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

type WireInt = number | bigint | string;
type ItfInt = { "#bigint": string };
type Resource = { tag: "Coord" | "Utxo" | "Token"; value: ItfInt };
type ItfMap<K, V> = { "#map": [K, V][] };
type QuintState = {
  next_token_id: ItfInt;
  token_interfaces: ItfMap<Resource, ItfInt>;
  token_owners: ItfMap<Resource, Resource>;
};
type Trace = { states: { state?: QuintState }[] };

type InputBinding =
  | "Detached"
  | "Missing"
  | { Declared: { owner: WireInt; storage: WireInt[] } };

type Program = {
  Load: {
    checkpoint: {
      Before: {
        phase: "Loading" | "Running" | "Finished";
        next_token: WireInt;
        input: InputBinding;
      };
    };
    interface: WireInt;
    storage: WireInt[];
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

function quintIntList(words: WireInt[]): string {
  return `List(${words.map(word => toBigInt(word).toString()).join(", ")})`;
}

function buildModule(program: Program): string {
  const { checkpoint: { Before }, interface: interfaceId, storage } = program.Load;
  const slot = toSafeNumber(Before.next_token);
  assert.ok(slot >= 0);

  let txEntry = "None";
  let inputTokens = "List()";
  if (Before.input === "Missing") {
    txEntry = `Some({ script: "entry", arguments: UNIT_VALUE, resource_ids: List(0, 0, 0, 0) })`;
    const prefix = Array.from({ length: slot }, () => "{ owner: 0, storage: UNIT_VALUE }");
    inputTokens = `List(${prefix.join(", ")})`;
  } else if (Before.input !== "Detached") {
    txEntry = `Some({ script: "entry", arguments: UNIT_VALUE, resource_ids: List(0, 0, 0, 0) })`;
    const prefix = Array.from({ length: slot }, () => "{ owner: 0, storage: UNIT_VALUE }");
    prefix.push(`{ owner: ${toBigInt(Before.input.Declared.owner)}, storage: ${quintIntList(Before.input.Declared.storage)} }`);
    inputTokens = `List(${prefix.join(", ")})`;
  }

  const action = `set_token_storage(${quintIntList(storage)}, ${toBigInt(interfaceId)})`;
  return `module observe_token_loading {
  import utils.* from "./utils"
  import starstream.* from "./starstream"

  action init_checkpoint = {
    state' = {
      tx_phase: ${Before.phase},
      tx_entry: ${txEntry},
      input_tokens: ${inputTokens},
      next_token_id: ${slot},
      ...new_tx
    }
  }

  run probe_enabled = init_checkpoint.then(${action})
  run probe_disabled = init_checkpoint.then(${action}.fail())
}
`;
}

async function observe(program: Program) {
  const slot = toSafeNumber(program.Load.checkpoint.Before.next_token);
  const dir = await mkdtemp(join(tmpdir(), "starstream-token-loading-"));
  try {
    for (const file of ["starstream.qnt", "utils.qnt"]) {
      await Bun.write(join(dir, file), Bun.file(join(specDir, file)));
    }
    await Bun.write(join(dir, "observe_token_loading.qnt"), buildModule(program));

    const run = Bun.spawnSync([
      quint,
      "test",
      "observe_token_loading.qnt",
      "--main",
      "observe_token_loading",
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
    const ifaceEntry = after.token_interfaces["#map"].find(
      ([token]) => token.tag === "Token" && toSafeNumber(token.value["#bigint"]) === slot,
    );
    assert.ok(ifaceEntry, "Expected bound token interface");
    const ownerEntry = after.token_owners["#map"].find(
      ([token]) => token.tag === "Token" && toSafeNumber(token.value["#bigint"]) === slot,
    );
    const owner = ownerEntry
      ? { Utxo: { id: toSafeNumber(ownerEntry[1].value["#bigint"]) } }
      : "Detached";
    return {
      Advanced: {
        next_token: toSafeNumber(after.next_token_id["#bigint"]),
        token: slot,
        interface: toSafeNumber(ifaceEntry[1]["#bigint"]),
        owner,
      },
    };
  } finally {
    await rm(dir, { recursive: true, force: true });
  }
}

const request = parseExactJson(await Bun.stdin.text()) as { protocol: string; inputs: { step: Program } };
assert.equal(request.protocol, "kink-implementation/6");
const result = await observe(request.inputs.step);
console.log(stringifyExactJson({ end: "final", cells: { result }, readings: [] }));
