import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { mkdir, mkdtemp } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { parseExactJson } from "../../../../krs-run";
import { cases, componentExport, fixtureDigest, readFixtures, revision, sourceTest, type Invocation } from "../fixtures";
import { project, type CheckedGraph, type GuestEnd } from "../project";

const repository = resolve(Bun.env.STARSTREAM_REPO ?? join(import.meta.dir, "../../../../../.."));
const cli = Bun.env.QUINT ?? join(repository, "starstream-interleaving-spec/node_modules/.bin/quint");
const evidence = await mkdtemp(join(tmpdir(), "starstream-quint-coordinators-"));
const spec = join(evidence, "spec");
await mkdir(spec);

function invoke(command: string[], cwd = repository) {
  const result = Bun.spawnSync(command, { cwd, stdout: "pipe", stderr: "pipe" });
  strictEqual(result.exitCode, 0, result.stdout.toString() + result.stderr.toString());
  return result.stdout;
}
const quintManifest = JSON.parse(invoke(["git", "show", `${revision}:starstream-interleaving-spec/package.json`]).toString());
const quintVersion = invoke([cli, "--version"]).toString().trim();
strictEqual(quintVersion, quintManifest.devDependencies["@informalsystems/quint"]);
const specPrefix = "starstream-interleaving-spec/spec/";
const files = invoke(["git", "ls-tree", "-r", "--name-only", revision, specPrefix]).toString().trim().split("\n");
for (const file of files) {
  const name = file.slice(specPrefix.length);
  ok(/^[a-z_]+\.qnt$/.test(name), `Unexpected Quint source path ${file}`);
  await Bun.write(join(spec, name), invoke(["git", "show", `${revision}:${file}`]));
}

type Target = { module: string; export: string };
type NativeRun = {
  entry: string; export: string; arguments: number[];
  statement: Entry;
  steps: NativeStep[];
  history: { entry: NativeStep; end: NativeStep; target: Target }[];
};
type CapturedGuest = GuestEnd & { cells: { invocations: unknown[]; guest: {
  effect_scopes: unknown[];
  resources: { instances: Record<string, unknown> };
} } };
type Prepared = {
  pinned_revision: string;
  source_test: string;
  workspace_source_sha256: string;
  definitions: { package: string; facet: string; sha256: string }[];
  checked: CheckedGraph;
  captures: { id: string; selector: string; invocations: Invocation[]; guest: CapturedGuest[] }[];
};

const native = await Bun.file(join(import.meta.dir, "native-traces.json")).json() as {
  pinned_revision: string; workspace_source_sha256: string; raw_capture_sha256: string; runs: NativeRun[];
};
const workspaceReceipt = await Bun.file(join(import.meta.dir, "../generated/workspace.json")).text();
const prepared = parseExactJson(workspaceReceipt) as Prepared;
const sourceDigest = fixtureDigest(readFixtures());
strictEqual(native.pinned_revision, revision);
strictEqual(prepared.pinned_revision, revision);
strictEqual(prepared.source_test, sourceTest);
strictEqual(native.workspace_source_sha256, sourceDigest);
strictEqual(prepared.workspace_source_sha256, sourceDigest);
deepStrictEqual(prepared.definitions.map(({ package: name, facet, sha256 }) => {
  ok(/^[0-9a-f]{64}$/.test(sha256));
  return `${name}:${facet}`;
}), ["starstream-syntax:parse", "starstream-typecheck:graph", "starstream-interpret:run"]);
const guests = cases.flatMap(({ id, selector, invocations }) => {
  const captured = prepared.captures.find(stored => stored.id === id);
  ok(captured);
  strictEqual(captured.selector, selector);
  deepStrictEqual(captured.invocations, invocations);
  strictEqual(captured.guest.length, invocations.length);
  return invocations.map((invocation, index) => ({ id, invocation, guest: captured.guest[index] }));
});
deepStrictEqual(native.runs.map(({ entry, export: name, arguments: args }) => ({ entry, name, args })),
  guests.map(({ invocation: { entry, name, arguments: args } }) => ({ entry, name: componentExport(name), args })));

type NativeStep = {
  event: string;
  script?: number[];
  method?: number[];
  effect?: number[];
  arguments?: number[];
  result?: number[];
  frame_id?: number;
  handled?: boolean;
};
type Entry = { script: number[]; arguments: number[] };
function identity(words?: number[]) {
  ok(words?.length === 8);
  const hex = words.map(word => {
    ok(Number.isInteger(word) && word >= 0 && word <= 0xffff_ffff);
    return word.toString(16).padStart(8, "0");
  });
  return JSON.stringify([1, 0, 3, 2, 5, 4, 7, 6].map(index => hex[index]).join(""));
}

function root(words?: number[]) {
  ok(words?.length === 4);
  // Every value-root word in these coordinator-only captures is an inline u32 limb.
  ok(words.every(word => Number.isInteger(word) && word >= 0 && word <= 0xffff_ffff));
  return `List(${words.join(", ")})`;
}

function qnt(step: NativeStep) {
  const { event, script, method, effect, arguments: args, result, frame_id, handled } = step;
  switch (event) {
    case "begin_execution": case "call_coordinator": return `${event}(${identity(script)}, ${root(args)})`;
    case "enter_call": return `${event}(${identity(method)}, ${root(args)})`;
    case "return": case "receive_call_result": case "resume_effect":
      return `${event}({ value: ${root(result)} })`;
    case "push_effect_handler_frame":
      ok(Number.isSafeInteger(frame_id));
      return `${event}(${frame_id})`;
    case "add_effect_handler": return `${event}(${identity(effect)})`;
    case "raise_effect": return `${event}(${identity(effect)}, ${root(args)})`;
    case "enter_effect_handler":
      ok(Number.isSafeInteger(frame_id));
      return `${event}(${frame_id}, ${identity(effect)}, ${root(args)})`;
    case "exit_effect_handler":
      strictEqual(typeof handled, "boolean");
      return `${event}(${handled}, { value: ${root(result)} })`;
    case "pop_effect_handler_frame": case "finalize_coordinator": case "finish_transaction": return event;
    default: throw new Error(`Unexpected activity in a coordinator-only trace: ${event}`);
  }
}

function decimal(value: { "#bigint": string } | string | number) {
  const number = Number(typeof value === "object" ? value["#bigint"] : value);
  ok(Number.isSafeInteger(number));
  return number;
}

async function replay(name: string, statement: Entry, actions: string[]) {
  const path = join(spec, name + ".qnt");
  const file = join(evidence, name + "_{test}_{seq}.json");
  // Only entry identity and arguments are captured as a statement. These
  // coordinator-only fixtures have no inputs, outputs, tokens, or signers.
  await Bun.write(path, `module replay_trace {
  import starstream.* from "./starstream"
  action init = { state' = new_transaction({ script: ${identity(statement.script)}, arguments: ${root(statement.arguments)} }, List(), List()) }
  run exact = init
${actions.map(action => `    .then(${action})`).join("\n")}
}
`);
  const observed = Bun.spawnSync([cli, "test", path, "--main=replay_trace", "--match=^exact$",
    "--backend=typescript", `--out-itf=${file}`, "--verbosity=3"], { stdout: "pipe", stderr: "pipe" });
  await Bun.write(join(evidence, name + ".log"), Buffer.concat([observed.stdout, observed.stderr]));
  strictEqual(observed.exitCode, 0, observed.stderr.toString() + observed.stdout.toString());
  const { states } = await Bun.file(file.replace("{test}", "exact").replace("{seq}", "0")).json();
  return states.map(({ state }) => state);
}

function guestCensus(action: Invocation, end: CapturedGuest) {
  const { cells } = end;
  const checked = project(prepared.checked, action, end);
  deepStrictEqual(cells.guest.effect_scopes, []);
  deepStrictEqual(cells.invocations, []);
  strictEqual(Object.keys(cells.guest.resources.instances).length, 0);
  const allocated = cells.guest.trace.instance_events.flatMap(event => {
    if (!("Enter" in event)) return [];
    const { process: { Coordinator: { id, declaration } }, target } = event.Enter;
    deepStrictEqual(declaration, target);
    return [{ ordinal: id + 1, target: { module: target.Declared.module, export: componentExport(target.Declared.name) } }];
  });
  strictEqual(allocated.length, checked.Run.instances.length);
  return allocated;
}

const census = [];
for (const [index, observed] of native.runs.entries()) {
  const { id, invocation, guest } = guests[index];
  const name = observed.entry.replace(/\.star$/, "");
  const states = await replay(name, observed.statement, [...observed.steps.map(qnt), "transaction_complete"]);
  strictEqual(states.length, observed.steps.length + 2);
  const allocated = new Map<number, Target>();
  const finalizers = [];
  for (let point = 1; point < states.length; point++) {
    const prior = states[point - 1];
    const current = states[point];
    const step = observed.steps[point - 1];
    const ordinal = decimal(prior.next_coordinator_id);
    if (decimal(current.next_coordinator_id) !== ordinal) {
      strictEqual(decimal(current.next_coordinator_id), ordinal + 1);
      strictEqual(current.curr.tag, "Coord");
      strictEqual(decimal(current.curr.value), ordinal);
      ok(step?.event === "begin_execution" || step?.event === "call_coordinator");
      const { entry, end, target } = observed.history[ordinal - 1];
      deepStrictEqual(entry, { event: "enter_call", method: step.script, arguments: step.arguments });
      strictEqual(end.event, "return");
      allocated.set(ordinal, target);
    }
    const owner = decimal(prior.next_coordinator_to_finalize);
    if (decimal(current.next_coordinator_to_finalize) !== owner) {
      strictEqual(decimal(current.next_coordinator_to_finalize), owner + 1);
      strictEqual(step?.event, "finalize_coordinator");
      const target = allocated.get(owner);
      ok(target);
      finalizers.push({ ordinal: owner, target });
    }
  }
  strictEqual(allocated.size, observed.history.length);
  strictEqual(states.at(-1).tx_phase.tag, "Finished");
  deepStrictEqual(finalizers, guestCensus(invocation, guest));
  census.push({ id, entry: observed.entry, finalizers });
}

const nested = native.runs[0];
const mutate = (words: number[]) => [((words[0] ^ 1) >>> 0), ...words.slice(1)];
const callee = nested.steps.findIndex(({ event }) => event === "call_coordinator") + 1;
const tamper = [];
for (const [name, index] of [["entry_method", 1], ["callee_method", callee]] as const) {
  const step = nested.steps[index];
  strictEqual(step.event, "enter_call");
  ok(step.method);
  await replay(name, nested.statement,
    [...nested.steps.slice(0, index).map(qnt), `${qnt({ ...step, method: mutate(step.method) })}.fail()`]);
  tamper.push({ name, step: index, rejected: step.event });
}
await replay("statement_entry", { ...nested.statement, script: mutate(nested.statement.script) },
  [`${qnt(nested.steps[0])}.fail()`]);
tamper.push({ name: "statement_entry", step: 0, rejected: "begin_execution" });

const authored = [
  "test_nested_and_repeated_calls_allocate_fresh_instances", "test_early_finish", "test_duplicate_finalization",
];
const controls = invoke([cli, "test", join(spec, "coordinator_calls_test.qnt"), "--main=coordinator_calls_test",
  `--match=^(${authored.join("|")})$`, "--backend=typescript", "--verbosity=3"]).toString();
for (const test of authored) ok(controls.includes(`ok ${test} passed 1 test(s)`));
await Bun.write(join(evidence, "authored-controls.log"), controls);
const guestCapture = new Bun.CryptoHasher("sha256").update(workspaceReceipt).digest("hex");
console.log(JSON.stringify({
  revision, quintVersion, sourceDigest, evidence,
  nativeCapture: native.raw_capture_sha256, guestCapture, guestDefinitions: prepared.definitions,
  census, tamper, authored,
}, null, 2));
