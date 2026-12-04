import assert from "node:assert/strict";
import { rm } from "node:fs/promises";
import { resolve } from "node:path";
import { parseInterleaverJson, stringifyInterleaverJson } from "../handoffs/interleave";
import { centeredWord, identity, qnt, stageExecution, type NativeStep, type RootWord } from "../quint-replay";

const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const repository = resolve(import.meta.dir, "../../../../..");
type Owner = { Coord: number } | { Utxo: number };
type Step = NativeStep & { kind?: string; entry_handle?: number; storage?: RootWord[] };
type Statement = {
  entry: { script: number[]; arguments: RootWord[] };
  inputs: { storage: RootWord[]; methods: number[][] }[];
  outputs: { utxo: number; storage: RootWord[]; methods: number[][] }[];
  input_tokens: unknown[]; output_tokens: unknown[]; signers: unknown[];
};
type Case = { batch_size: number; trace: Step[]; statement: Statement };
type Index = { "#bigint": string };
type Resource = { tag: "Coord" | "Utxo"; value: Index };
type State = {
  tx_phase: { tag: string }; curr: Resource; next_utxo_id: Index;
  outputs_seen: Index; output_cursor: Index;
  utxo_lifecycle: { "#map": [Resource, { tag: string }][] };
};

function root(words?: RootWord[]) {
  assert.equal(words?.length, 4);
  return `List(${words!.map(centeredWord).join(", ")})`;
}

function method(words?: number[]) {
  return JSON.stringify(identity(words));
}

function action(step: Step) {
  switch (step.event) {
    case "set_storage":
      assert.equal(step.kind, "utxo");
      assert.ok(Number.isSafeInteger(step.entry_handle) && step.entry_handle! >= 0);
      return `set_storage(${root(step.storage)}, ${step.entry_handle})`;
    case "get_storage": return `get_storage({ value: ${root(step.storage)} })`;
    case "preload_method": case "read_abi": return `${step.event}(${method(step.method)})`;
    case "yield_begin": case "skip_consumed": case "finalize_coordinator": case "finish_transaction": return step.event;
    default: return qnt(step);
  }
}

const numberOf = (index: Index) => Number(index["#bigint"]);

function actionOwner(step: Step, before: State, after: State): Owner | null {
  switch (step.event) {
    case "set_storage":
      assert.equal(numberOf(after.next_utxo_id), numberOf(before.next_utxo_id) + 1);
      return { Utxo: numberOf(before.next_utxo_id) };
    case "get_storage":
      assert.equal(numberOf(after.outputs_seen), numberOf(before.outputs_seen) + 1);
      return { Utxo: numberOf(before.output_cursor) };
    case "enter_call": case "call_method": case "yield_begin": case "return": case "receive_call_result":
      return before.curr.tag === "Coord" ? { Coord: numberOf(before.curr.value) } : { Utxo: numberOf(before.curr.value) };
    case "preload_method": case "begin_execution": case "read_abi": case "skip_consumed": case "finalize_coordinator": case "finish_transaction":
      return null;
    default: throw new Error(`Unexpected transaction digest action ${step.event}`);
  }
}

async function replay({ trace, statement }: Case) {
  assert.deepEqual([statement.input_tokens, statement.output_tokens, statement.signers], [[], [], []]);
  const renderIo = ({ storage, methods }: Statement["inputs"][number]) =>
    `storage: ${root(storage)}, methods: List(${methods.map(method).join(", ")})`;
  const inputs = statement.inputs.map(input => `{ ${renderIo(input)} }`);
  const outputs = statement.outputs.map(output => {
    assert.ok(Number.isSafeInteger(output.utxo) && output.utxo >= 0);
    return `{ utxo: ${output.utxo}, ${renderIo(output)} }`;
  });
  const entry = `{ script: ${method(statement.entry.script)}, arguments: ${root(statement.entry.arguments)} }`;
  const { evidence, run } = await stageExecution(repository, pin, "starstream-digest-quint-",
    `new_transaction(${entry}, List(${inputs.join(", ")}), List(${outputs.join(", ")}))`);
  try {
    const states = await run<State>("digest_original", [...trace.map(action), "transaction_complete"]);
    assert.equal(states[0].tx_phase.tag, "Loading");
    assert.equal(states.length, trace.length + 2);
    const terminal = states.at(-1)!;
    assert.equal(terminal.tx_phase.tag, "Finished");
    assert.deepEqual(states.at(-2), terminal);
    const owners = trace.map((step, index) => actionOwner(step, states[index], states[index + 1]));
    const outputSlots = trace.flatMap((step, index) => step.event === "get_storage" ? [numberOf(states[index].output_cursor)] : []);
    const [[resource, lifecycle]] = terminal.utxo_lifecycle["#map"];
    assert.equal(terminal.utxo_lifecycle["#map"].length, 1);
    assert.equal(resource.tag, "Utxo");
    assert.equal(numberOf(resource.value), 0);
    return { event_owners: owners, output_slots: outputSlots, utxo_lifecycle: lifecycle.tag, output_count: numberOf(terminal.outputs_seen) };
  } finally {
    await rm(evidence, { recursive: true, force: true });
  }
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: {
  source: { $hex: string }; entry_path: string; test_suite: string; test_name: string;
} };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.test_suite, "starstream-interleaving-prover/transaction_conformance");
assert.equal(inputs.test_name, "transaction_digest_rejects_wrong_instance_roots");
const expected = /^(retained|consumed)-(utxo-0|coord-1)\.json$/.exec(inputs.entry_path);
assert.ok(expected);
const bytes = Buffer.from(inputs.source.$hex, "hex");
const test = parseInterleaverJson(bytes.toString()) as Case;
assert.equal(test.batch_size, 3);
assert.equal(test.statement.outputs.length, expected[1] === "retained" ? 1 : 0);
let projection: unknown;
if (Bun.argv.includes("--native")) {
  const oracle = Bun.env.STARSTREAM_DIGEST_BOUNDARY_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_DIGEST_BOUNDARY_ORACLE to the pinned proof-free observer");
  const observed = Bun.spawnSync([oracle], { stdin: bytes });
  assert.equal(observed.exitCode, 0, observed.stderr.toString());
  const { projection: value, digest } = parseInterleaverJson(observed.stdout.toString());
  assert.deepEqual(digest.owner, expected[2] === "utxo-0" ? { Utxo: 0 } : { Coord: 1 });
  if (Bun.argv.includes("--detail")) console.error(stringifyInterleaverJson(digest));
  projection = value;
} else {
  projection = await replay(test);
}
const diagnostic = JSON.stringify(projection, (_key, value) =>
  value !== null && typeof value === "object" && !Array.isArray(value)
    ? Object.fromEntries(Object.entries(value).sort(([left], [right]) => left.localeCompare(right))) : value);
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
