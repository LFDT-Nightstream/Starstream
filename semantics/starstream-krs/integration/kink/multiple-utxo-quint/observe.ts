import assert from "node:assert/strict";
import { chmod, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { invokeExport } from "../../../interpret/run";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { guestOutcome, guestTrace, logicalReplayEncoding, type ByteString } from "../handoffs/guest-transaction";
import { methods, parseInterleaverJson, stringifyInterleaverJson, type Root } from "../handoffs/interleave";
import { feedFreshUtxos } from "../utxo-finalization/feed";
import { attributeFinalization, type Output } from "../utxo-finalization/suffix";

const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const repository = resolve(import.meta.dir, "../../../../..");
const proofOwners = Bun.argv.includes("--two-utxo-proof");
const distinct = proofOwners || Bun.argv.includes("--distinct-utxos");
const entry_path = proofOwners ? "main.star" : distinct ? "distinct-utxo-types.star" : "multi-utxo.star";
const script = proofOwners ? "spend" : "example";
const allocationCount = distinct ? 2 : 3;

function command(argv: string[], options: { stdin?: Buffer; env?: Record<string, string | undefined> } = {}) {
  const run = Bun.spawnSync(argv, options);
  assert.equal(run.exitCode, 0, run.stderr.toString());
  return run.stdout;
}

function pinned(path: string) {
  return command(["git", "-C", repository, "show", `${pin}:${path}`]).toString();
}

function integer(value: unknown) {
  assert.ok(typeof value === "number" && Number.isSafeInteger(value));
  return value;
}

function scalarRoot(words: Root) {
  assert.deepEqual(words.slice(1), [0, 0, 0]);
  return integer(words[0]);
}

async function projectGuest(source: ByteString, executionOnly: boolean) {
  const graph = await loadFixtureGraph({ source, entry_path, workspace: false, fixture_sources: [], fixture_paths: [] });
  const run = invokeExport(elaborateGraph(graph), { contract: entry_path, name: script, arguments: [] });
  const outcome = guestOutcome(run);
  assert.ok(run.class === "finished" && "Returned" in outcome);
  const { instance_events, application_events } = guestTrace(run);
  assert.deepEqual(application_events, []);
  const feed = feedFreshUtxos(instance_events, outcome.Returned.resources, logicalReplayEncoding(), methods, executionOnly);
  const allocations = instance_events.flatMap(event => "Create" in event ? [event.Create] : []);
  const slots = new Map(allocations.map(({ handle }, slot) => [handle, slot]));
  assert.equal(slots.size, allocationCount);
  const initial = allocations.map(({ arguments: args }) => {
    assert.equal(args.length, 1);
    return integer(args[0]);
  });
  const targets = instance_events.flatMap(event => {
    if (!("Call" in event)) return [];
    assert.ok("Utxo" in event.Call.callee);
    assert.deepEqual(event.Call.arguments, []);
    return [integer(slots.get(event.Call.callee.Utxo.id))];
  });
  const consumed = instance_events.flatMap(event => "Retire" in event ? [integer(slots.get(event.Retire.handle))] : []);
  const entered = new Map(instance_events.flatMap(event =>
    "Enter" in event ? [[JSON.stringify(event.Enter.process), event.Enter.process] as const] : []));
  const owners = [...entered.values()].map(process => {
    if ("Coordinator" in process) return { Coord: process.Coordinator.id + 1 };
    assert.ok("Utxo" in process);
    return { Utxo: integer(slots.get(process.Utxo.id)) };
  });
  return { feed, initial, targets, consumed, owners };
}

type Step =
  | { event: "begin_execution"; script: number[]; arguments: Root }
  | { event: "enter_call" | "register_method"; method: number[]; arguments: Root }
  | { event: "new_utxo" | "enter_constructor"; constructor: number[]; arguments: Root }
  | { event: "receive_new_resource_handle"; resource: number }
  | { event: "call_method"; resource: number; method: number[]; arguments: Root }
  | { event: "return" | "receive_call_result"; result: Root }
  | { event: "yield_begin" }
  | Parameters<typeof attributeFinalization>[0][number];

type Index = { "#bigint": string };
type Resource = { tag: string; value: Index };
type State = {
  tx_phase: { tag: string }; tx_entry: { tag: string }; curr: Resource;
  call_stack: unknown[]; output_cursor: Index; outputs_seen: Index; next_utxo_id: Index;
  abi_registrations: { "#map": [Resource, string[]][] };
  utxo_lifecycle: { "#map": [Resource, { tag: string }][] };
  resource_resolver: { "#map": [{ holder: Resource; handle: Index }, Resource][] };
};
type Replay = { states: { state: State }[] };
type Rejection = {
  index: number; call: Step; enter: Step; original_selector: string; foreign_selector: string;
};
type Execution = { trace: Step[]; process_count: number; wrong_type_rejection?: Rejection };
type Transaction = Execution & {
  statement: {
    entry: { arguments: Root; script: number[] };
    inputs: unknown[]; input_tokens: unknown[]; outputs: Output[]; output_tokens: unknown[]; signers: unknown[];
  };
  output_storage: { fields: string[]; scalars: Record<string, unknown> }[];
  coroutine_bindings?: { owner: Owner; process: number; chain: Root }[];
};
type Guest = Awaited<ReturnType<typeof projectGuest>>;
type Owner = { Coord: number } | { Utxo: number };

function observe(execution: Execution, replay: Replay, executionOnly: boolean, guest?: Guest) {
  const { trace, process_count } = execution;
  const boundary = executionOnly ? trace.length : trace.findIndex(step => step.event === "get_storage" || step.event === "skip_consumed");
  assert.ok(boundary > 0);
  const steps = trace.slice(0, boundary);
  const [entry, enter] = steps;
  assert.ok(entry.event === "begin_execution" && enter.event === "enter_call");
  assert.deepEqual([entry.script, entry.arguments], [enter.method, enter.arguments]);
  assert.ok(steps.at(-1)?.event === "return");
  const initial = replay.states[0].state;
  const after = replay.states[boundary].state;
  const terminal = replay.states.at(-1)!.state;
  assert.equal(replay.states.length, trace.length + 2);
  assert.deepEqual(replay.states.at(-2)?.state, terminal);
  assert.equal(initial.tx_phase.tag, "Loading");
  assert.equal(after.tx_phase.tag, "Running");
  assert.equal(terminal.tx_phase.tag, executionOnly ? "Running" : "Finished");
  assert.equal(terminal.tx_entry.tag, executionOnly ? "None" : "Some");
  assert.equal(terminal.curr.tag, "Coord");
  assert.deepEqual(after.call_stack, []);
  assert.deepEqual(terminal.call_stack, []);

  const receives = steps.filter(step => step.event === "receive_new_resource_handle");
  const constructors = steps.filter(step => step.event === "new_utxo");
  const constructorEntries = steps.filter(step => step.event === "enter_constructor");
  assert.equal(receives.length, allocationCount);
  if (distinct) assert.equal(new Set(constructors.map(step => step.constructor.join(","))).size, allocationCount);
  assert.equal(constructors.length, receives.length);
  assert.deepEqual(constructorEntries.map(step => [step.constructor, step.arguments]),
    constructors.map(step => [step.constructor, step.arguments]));
  const slots = new Map(receives.map(({ resource }, slot) => [resource, slot]));
  assert.equal(slots.size, receives.length);
  const lifecycle = after.utxo_lifecycle["#map"];
  const allocation = receives.map(({ resource }, slot) => {
    const binding = after.resource_resolver["#map"].find(([key]) => key.handle["#bigint"] === String(resource));
    assert.ok(binding);
    const [key, target] = binding;
    assert.equal(key.holder.tag, "Coord");
    assert.equal(target.tag, "Utxo");
    assert.equal(target.value["#bigint"], String(slot));
    const tag = lifecycle.find(([id]) => id.tag === "Utxo" && id.value["#bigint"] === String(slot))?.[1].tag;
    const abi = after.abi_registrations["#map"].find(([id]) => id.tag === "Utxo" && id.value["#bigint"] === String(slot))?.[1];
    assert.ok(tag && abi);
    return { slot, initial: guest?.initial[slot] ?? scalarRoot(constructors[slot].arguments), lifecycle: tag, abi };
  });
  const calls = steps.flatMap((step, index) => {
    if (step.event !== "call_method") return [];
    const callee = steps[index + 1];
    assert.ok(callee?.event === "enter_call");
    assert.deepEqual([callee.method, callee.arguments], [step.method, step.arguments]);
    assert.deepEqual(step.arguments, [0, 0, 0, 0]);
    return [{ slot: integer(slots.get(step.resource)), selector: step.method, retires: steps[index + 2]?.event === "yield_begin" }];
  });
  if (distinct) {
    const registrations = allocation.flatMap(({ abi }) => abi);
    assert.equal(new Set(registrations).size, registrations.length);
  }
  const consumed = allocation.filter(item => item.lifecycle === "Consumed").map(item => item.slot);
  assert.deepEqual(calls.filter(call => call.retires).map(call => call.slot), consumed);
  if (guest) {
    assert.deepEqual(calls.map(call => call.slot), guest.targets);
    assert.deepEqual(consumed, guest.consumed);
  }
  const common = {
    mode: executionOnly ? "execution-only" : "transaction",
    phases: [initial.tx_phase.tag, after.tx_phase.tag, terminal.tx_phase.tag],
    process_count,
    allocation,
    calls,
    consumed,
    events: steps.map(step => step.event),
    terminal_coordinator: integer(Number(terminal.curr.value["#bigint"])),
    allocated: integer(Number(after.next_utxo_id["#bigint"])),
    finalized: { cursor: Number(terminal.output_cursor["#bigint"]), outputs: Number(terminal.outputs_seen["#bigint"]) },
  };
  const artifact = {
    entry_identity: entry.script,
    constructors: constructors.map((step, slot) => ({
      slot, identity: step.constructor, arguments: step.arguments, handle: receives[slot].resource,
    })),
  };
  if (executionOnly) {
    assert.deepEqual(common.finalized, { cursor: 0, outputs: 0 });
    const rejection = execution.wrong_type_rejection;
    if (rejection) {
      assert.ok(distinct);
      const { index, call, enter: wrongEntry, original_selector, foreign_selector } = rejection;
      const original = steps[index];
      assert.ok(original?.event === "call_method" && call.event === "call_method" && wrongEntry.event === "enter_call");
      assert.equal(call.resource, original.resource);
      assert.deepEqual(call.arguments, original.arguments);
      assert.deepEqual(wrongEntry.method, call.method);
      assert.deepEqual(wrongEntry.arguments, call.arguments);
      assert.notDeepEqual(original.method, call.method);
      const target = integer(slots.get(call.resource));
      const before = replay.states[index].state;
      const abi = before.abi_registrations["#map"].find(([resource]) =>
        resource.tag === "Utxo" && resource.value["#bigint"] === String(target))?.[1];
      assert.ok(abi?.includes(original_selector));
      assert.ok(!abi.includes(foreign_selector));
      const owner = before.abi_registrations["#map"].find(([resource, registered]) =>
        resource.tag === "Utxo" && registered.includes(foreign_selector))?.[0];
      assert.ok(owner);
      const foreignOwner = integer(Number(owner.value["#bigint"]));
      assert.notEqual(foreignOwner, target);
      if (Bun.argv.includes("--detail")) console.error(stringifyInterleaverJson({ ...artifact, rejection }));
      return {
        ...common,
        mode: "wrong-type-method",
        rejection: {
          first_disabled_index: index, event: call.event, target, foreign_owner: foreignOwner,
          original_selector, foreign_selector, registered_before_call: abi,
          changed_selector: call.method, changed_entry_selector: wrongEntry.method,
        },
      };
    }
    if (Bun.argv.includes("--detail")) console.error(stringifyInterleaverJson(artifact));
    return common;
  }

  const { statement, output_storage, coroutine_bindings } = execution as Transaction;
  let coroutineOwners: Owner[] | undefined;
  if (proofOwners) {
    assert.deepEqual(statement.outputs.map(output => output.utxo), [1]);
    coroutineOwners = guest?.owners ?? coroutine_bindings?.map(binding => binding.owner);
    assert.deepEqual(coroutineOwners, [{ Coord: 1 }, { Utxo: 0 }, { Utxo: 1 }]);
    if (!guest) {
      assert.ok(coroutine_bindings);
      assert.deepEqual(coroutine_bindings.map(binding => binding.process), [0, 1, 2]);
      assert.notDeepEqual(coroutine_bindings[1].chain, coroutine_bindings[2].chain);
    }
  }
  assert.deepEqual(statement.entry, { arguments: entry.arguments, script: entry.script });
  assert.equal(output_storage.length, guest ? 0 : statement.outputs.length);
  const suffix = trace.slice(boundary) as Parameters<typeof attributeFinalization>[0];
  const finalization = attributeFinalization(suffix, allocation.length, 1, statement.outputs,
    (root, index) => {
      const stored = guest ? guest.feed.storage(root) : output_storage[index].scalars;
      const slot = statement.outputs[index].utxo;
      const field = distinct && slot === 1 ? "value" : "count";
      if (guest) assert.deepEqual(Object.keys(stored), [field]);
      return { [field]: integer(stored[field]) };
    }, selector => selector.join(","));
  if (Bun.argv.includes("--detail")) console.error(stringifyInterleaverJson({
    ...artifact, coroutine_bindings, outputs: statement.outputs.map(({ utxo, storage }, index) => ({
      slot: utxo, root: storage,
      fields: guest ? Object.keys(guest.feed.storage(storage)) : output_storage[index].fields,
      ...(distinct ? { scalar_values: guest ? guest.feed.storage(storage) : output_storage[index].scalars } : {}),
    })),
  }));
  return {
    ...common,
    finalization,
    ...(proofOwners ? { coroutine_owners: coroutineOwners } : {}),
    statement: {
      inputs: statement.inputs.length, input_tokens: statement.input_tokens.length,
      output_tokens: statement.output_tokens.length, signers: statement.signers,
      outputs: statement.outputs.map(output => output.utxo),
    },
  };
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: {
  source: ByteString; entry_path: string; workspace: boolean; test_name: string;
} };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, entry_path);
assert.equal(inputs.workspace, false);
const wrongType = inputs.test_name === "wrong-type-method";
assert.ok(inputs.test_name === "execution-only" || inputs.test_name === "transaction" || (distinct && wrongType));
const executionOnly = inputs.test_name !== "transaction";
const source = Buffer.from(inputs.source.$hex, "hex").toString();
const harness = pinned("starstream-proving-runtime/tests/common/mod.rs");
const constant = distinct ? "DISTINCT_UTXO_TYPES" : "MULTI_UTXO";
const raw = new RegExp(`^pub const ${constant}: &str = r#"([\\s\\S]*?)"#;`, "m");
const original = raw.exec(harness)?.[1];
assert.ok(original);
if (proofOwners) {
  assert.equal(inputs.test_name, "transaction");
  const boundary = original.indexOf("script fn example()");
  assert.ok(boundary >= 0);
  const body = pinned("starstream-proving-runtime/tests/runtime_e2e.rs").split("async fn two_utxo_proofs_keep_order_and_bind_each_finalized_root()")[1];
  assert.ok(body);
  const suffix = body.match(/format!\(\s*"\{contracts\}([^"\\]*)",?\s*\)/)?.[1];
  assert.ok(suffix);
  assert.equal(source, original.slice(0, boundary) + suffix.replaceAll("{{", "{").replaceAll("}}", "}"));
} else {
  assert.equal(source, original);
}
const peer = Bun.argv[2];
assert.ok(peer === "native-capture" || peer === "guest-projection");
const oracle = Bun.env.STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE;
assert.ok(oracle, "Set STARSTREAM_MINIMAL_METHOD_QUINT_ORACLE to the shared pinned adapter");
const quint = join(repository, "starstream-interleaving-spec/node_modules/.bin/quint");
const version = JSON.parse(pinned("starstream-interleaving-spec/package.json")).devDependencies["@informalsystems/quint"];
assert.equal(command([quint, "--version"]).toString().trim(), version);
const guest = peer === "guest-projection" ? await projectGuest(inputs.source, executionOnly) : undefined;
const request = guest ? { instances: guest.feed.projection.instances } : { source, script };
const scratch = await mkdtemp(join(tmpdir(), "starstream-multiple-utxo-quint-"));
try {
  const shim = join(scratch, "quint");
  await Bun.write(shim, Bun.file(join(import.meta.dir, "../token-replay/minted-quint/capture-quint.ts")));
  await chmod(shim, 0o700);
  const itf = join(scratch, "replay.json");
  const args = executionOnly ? [oracle, peer, "--execution-only"] : [oracle, peer];
  if (wrongType) args.push("--wrong-type-method");
  if (proofOwners && !guest) args.push("--coroutine-bindings");
  const result = command(args, {
    stdin: Buffer.from(stringifyInterleaverJson({ ...request, quint: shim })),
    env: { ...Bun.env, STARSTREAM_MINT_QUINT: quint, STARSTREAM_MINT_ITF: itf },
  });
  const replay = parseInterleaverJson(result.toString()) as Execution;
  assert.equal(Boolean(replay.wrong_type_rejection), wrongType);
  const facts = observe(replay, await Bun.file(itf).json(), executionOnly, guest);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: stringifyInterleaverJson(facts) }, readings: [] }));
} finally {
  await rm(scratch, { recursive: true, force: true });
}
