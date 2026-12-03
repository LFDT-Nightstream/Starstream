import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

type ItfInt = { "#bigint": string };
type Resource = { tag: "Coord" | "Utxo" | "Token"; value: ItfInt };
type ItfMap<K, V> = { "#map": [K, V][] };
type State = {
  tx_phase: { tag: "Loading" | "Running" | "Finished" };
  curr_cid_phase: { tag: string };
  curr: Resource;
  call_stack: unknown[];
  instance_stack: Resource[];
  effect_local_depth: ItfInt;
  resource_resolver: ItfMap<{ holder: Resource; handle: ItfInt }, Resource>;
  token_interfaces: ItfMap<Resource, ItfInt>;
  token_owners: ItfMap<Resource, Resource>;
};
type Trace = { states: { state?: State }[] };
type Expr = { kind: "int"; value: number } | { kind: "app"; opcode: string; args: Expr[] } | { kind: "name"; name: string };
type Parsed = { modules: { name: string; declarations: { name: string; expr: Expr }[] }[] };

const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const repository = Bun.env.STARSTREAM_REPOSITORY ?? resolve(import.meta.dir, "../../../..");
const quint = join(repository, "starstream-interleaving-spec/node_modules/.bin/quint");
const detached = "detached_payment";
const callback = "test_attach_binds_owner_across_callback";
const wrongInterface = "test_attach_rejects_a_different_token_interface";
const ownedInput = "test_attach_requires_detach_for_a_ledger_input";
const otherOwner = "test_attach_to_other_holder_requires_detach";

function number(word: ItfInt) {
  const value = Number(word["#bigint"]);
  assert.ok(Number.isSafeInteger(value), "Expected an exact integer in the chosen attachment fixtures");
  return value;
}

function identity(resource: Resource, tag?: Resource["tag"]) {
  if (tag) assert.equal(resource.tag, tag);
  return number(resource.value);
}

function coordinate(resource: Resource) {
  return { [resource.tag]: { id: identity(resource) } };
}

function project(state: State) {
  const invocation = state.curr_cid_phase.tag;
  const resolver = state.resource_resolver["#map"].map(([{ holder, handle }, resource]) => [
    { Key: { handle: number(handle), holder: coordinate(holder) } }, coordinate(resource),
  ]);
  resolver.sort(([left], [right]) => Buffer.from(JSON.stringify(left)).compare(Buffer.from(JSON.stringify(right))));
  return { Checkpoint: {
    transaction: state.tx_phase.tag,
    invocation: ["Executing", "EffectHandlerExecuting", "CallEnterPending"].includes(invocation) ? invocation : "Other",
    current: coordinate(state.curr),
    call_depth: state.call_stack.length,
    instances: state.instance_stack.map(coordinate),
    effect_depth: number(state.effect_local_depth),
    resolver,
    interfaces: Object.fromEntries(state.token_interfaces["#map"].map(([token, id]) => [identity(token, "Token"), number(id)])),
    owners: Object.fromEntries(state.token_owners["#map"].map(([token, owner]) => [identity(token, "Token"), identity(owner, "Utxo")])),
  } };
}

function callArguments(parsed: Parsed, module: string, selector: string, opcode: "attach" | "enter_attach") {
  const main = parsed.modules.find((item) => item.name === module);
  const run = main?.declarations.find((item) => item.name === selector);
  assert.ok(run);
  const calls = (expr: Expr): Expr[][] => expr.kind !== "app" ? [] :
    expr.opcode === opcode ? [expr.args] : expr.args.flatMap(calls);
  const [args, ...remaining] = calls(run.expr);
  assert.equal(remaining.length, 0, `Expected only one ${opcode} in ${selector}`);
  assert.equal(args?.length, 2);
  assert.ok(args[0].kind === "int" && Number.isSafeInteger(args[0].value));
  assert.ok(args[1].kind === "int" && Number.isSafeInteger(args[1].value));
  return [args[0].value, args[1].value] as const;
}

function runQuint(args: string[], cwd: string) {
  const run = Bun.spawnSync([quint, ...args], { cwd });
  assert.equal(run.exitCode, 0, `${run.stdout.toString()}\n${run.stderr.toString()}`);
}

async function observe() {
  const dir = await mkdtemp(join(tmpdir(), "starstream-token-attach-"));
  try {
    for (const file of ["test.qnt", "starstream.qnt", "utils.qnt"]) {
      const capture = Bun.spawnSync(["git", "show", `${revision}:starstream-interleaving-spec/spec/${file}`], { cwd: repository });
      assert.equal(capture.exitCode, 0, capture.stderr.toString());
      await Bun.write(join(dir, file), capture.stdout);
    }
    const authored = "owned-destination.qnt";
    await Bun.write(join(dir, authored), Bun.file(join(import.meta.dir, authored)));
    const parse = async (file: string) => {
      const output = `${file}.json`;
      runQuint(["parse", file, "--out", output], dir);
      return await Bun.file(join(dir, output)).json() as Parsed;
    };
    const official = await parse("test.qnt");
    const control = await parse(authored);
    const originalSelectors = [detached, callback, wrongInterface, ownedInput];
    const test = (file: string, main: string, selectors: string[]) => runQuint([
      "test", file, "--main", main, "--match", `^(${selectors.join("|")})$`, "--backend=typescript",
      `--out-itf=${join(dir, "{test}_{seq}.json")}`,
    ], dir);
    test("test.qnt", "replay_trace", originalSelectors);
    test(authored, "owned_destination", [otherOwner]);
    const read = async (selector: string) => {
      const [file, ...remaining] = [...new Bun.Glob(`${selector}_*.json`).scanSync(dir)];
      assert.ok(file && remaining.length === 0, `Expected one trace for ${selector}`);
      const trace = await Bun.file(join(dir, file)).json() as Trace;
      return trace.states;
    };
    const [attachRun, enteredRun, wrongRun, ownedRun, otherRun] = await Promise.all([...originalSelectors, otherOwner].map(read));
    const beforeAttach = attachRun.at(-2)?.state;
    const afterAttach = attachRun.at(-1)?.state;
    assert.ok(beforeAttach && afterAttach);
    assert.deepEqual(enteredRun.slice(0, attachRun.length), attachRun);
    assert.deepEqual(wrongRun.slice(0, attachRun.length), attachRun);
    const afterEnter = enteredRun[attachRun.length]?.state;
    assert.ok(afterEnter);
    assert.deepEqual(enteredRun[attachRun.length + 1]?.state, afterEnter, "Original assertion must leave the state unchanged");
    assert.equal(enteredRun.length, attachRun.length + 5, "Expected callback assertion, return, receive, and repeated attach");
    assert.equal(wrongRun.length, attachRun.length + 1);
    const disabledCheckpoint = (trace: Trace["states"]) => {
      const before = trace.at(-2)?.state;
      assert.ok(before && trace.at(-1)?.state === undefined, "Expected a disabled action with no successor");
      return before;
    };
    const attach = (source: Parsed, module: string, selector: string, checkpoint: State) => {
      const [token, destination] = callArguments(source, module, selector, "attach");
      return { Attach: { checkpoint: project(checkpoint), token, destination } };
    };
    const enter = (selector: string, checkpoint: State) => {
      const [destination, interfaceId] = callArguments(official, "replay_trace", selector, "enter_attach");
      return { EnterAttach: { checkpoint: project(checkpoint), destination, interface: interfaceId } };
    };
    const originalAttach = (selector: string, checkpoint: State) => attach(official, "replay_trace", selector, checkpoint);
    const advanced = (state: State) => ({ Advanced: { checkpoint: project(state) } });
    return [
      { id: "detached-payment-attach", program: originalAttach(detached, beforeAttach), result: advanced(afterAttach), selector: detached },
      { id: "callback-enters-with-owner", program: enter(callback, afterAttach), result: advanced(afterEnter), selector: callback },
      { id: "repeated-attach-refused", program: originalAttach(callback, disabledCheckpoint(enteredRun)), result: "Disabled", selector: callback },
      { id: "wrong-callback-interface", program: enter(wrongInterface, disabledCheckpoint(wrongRun)), result: "Disabled", selector: wrongInterface },
      { id: "owned-ledger-input", program: originalAttach(ownedInput, disabledCheckpoint(ownedRun)), result: "Disabled", selector: ownedInput },
      { id: "owned-input-to-other-holder", program: attach(control, "owned_destination", otherOwner, disabledCheckpoint(otherRun)), result: "Disabled", selector: otherOwner },
    ];
  } finally {
    await rm(dir, { recursive: true, force: true });
  }
}

if (Bun.argv.includes("--capture")) {
  for (const { id, program, selector } of await observe()) {
    const directory = join(import.meta.dir, "cases");
    await Bun.write(join(directory, `${id}.json`), `${JSON.stringify(program, null, 2)}\n`);
    await Bun.write(join(directory, `${id}.toml`), `[inputs]\nPGM = { "$data-file" = "${id}.json" }\n\n[provenance]\nfound_by = "Quint selector ${selector}"\n`);
  }
} else {
  const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: { step?: unknown } };
  assert.equal(protocol, "kink-implementation/6");
  const matched = (await observe()).find(({ program }) => Bun.deepEquals(inputs.step, program));
  assert.ok(matched, "Expected exact attachment input from the pinned trace");
  console.log(JSON.stringify({ end: "final", cells: { result: matched.result }, readings: [] }));
}
