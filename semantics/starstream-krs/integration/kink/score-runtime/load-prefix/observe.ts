import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { join } from "node:path";
import { runDefinition } from "../../../../krs-run";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { entry, pinnedRevision, repository, sourceFile } from "../fixture";

type Methods = "End" | { Method: { name: string; rest: Methods } };
type Resource = { Declared: { module: string; kind: string; name: string } };
type Checkpoint = {
  resource: Resource; point: number; storage: { chips: number; mult: number };
  methods: Methods; arguments: unknown[]; locals: Record<string, unknown>;
};
type Return = {
  Returned: {
    ty: unknown;
    value: unknown;
    resources: Record<string, { Live: Checkpoint }>;
  };
};

const constructor = { Declared: { module: entry, kind: "Constructor", name: "ScoreProgress::new" } };
const method = { Declared: { module: entry, kind: "Method", name: "ScoreProgress::get_chips" } };

function run(artifact: unknown, actions: unknown[], hydrated: unknown[] = []) {
  return runDefinition("starstream-interpret", "run", "--input", `PGM=${JSON.stringify(artifact)}`,
    "--input", `ENTRY=${JSON.stringify(entry)}`, "--input", `ACTIONS=${JSON.stringify(actions)}`,
    "--input", `HYDRATED=${JSON.stringify(hydrated)}`);
}

const construct = { ConstructResource: { target: constructor, arguments: [] } };
const getter = (handle: number) => ({ CallResourceMethod: { handle, target: method, arguments: [] } });

function returns(run: ReturnType<typeof runDefinition>) {
  strictEqual(run.class, "finished", `Unexpected run ${run.reason ?? run.class}`);
  strictEqual(run.cells.outcome, "completed");
  const { trace } = run.cells.guest as { trace: { application_events: unknown[]; instance_events: Record<string, unknown>[] } };
  const results = (run.cells.resource_call_results as Return[]).map(({ Returned }) => Returned);
  return { results, events: trace.application_events.length, instanceEvents: trace.instance_events };
}

function project(state: Checkpoint) {
  return { point: state.point, storage: state.storage };
}

function methodsByDigest(methods: Methods) {
  const hashes = [];
  while (methods !== "End") {
    const digest = Buffer.from(new Bun.CryptoHasher("sha256").update(methods.Method.name).digest());
    hashes.push([0, 8, 16, 24].map(offset => digest.readBigUInt64LE(offset).toString()));
    methods = methods.Method.rest;
  }
  return hashes;
}

function observePrefix(artifact: unknown) {
  const live = returns(run(artifact, [construct, getter(0)]));
  strictEqual(live.results.length, 2);
  const [construction, call] = live.results;
  const { Handle: { id: handle, resource } } = construction.value as { Handle: { id: number; resource: Resource } };
  deepStrictEqual(resource, { Declared: { module: entry, kind: "Utxo", name: "ScoreProgress" } });
  deepStrictEqual(construction.ty, { Resource: { declaration: resource } });
  const saved = construction.resources[handle].Live;
  const { methods, ...snapshot } = saved;
  const restoredHandle = 17;
  const fresh = returns(run(artifact, [getter(restoredHandle)], [{ Snapshot: { id: restoredHandle, ...snapshot } }]));
  strictEqual(fresh.results.length, 1);
  const [replayed] = fresh.results;
  deepStrictEqual(live.instanceEvents.map(event => Object.keys(event)[0]), ["Enter", "Suspend", "Enter", "Return"]);
  deepStrictEqual(fresh.instanceEvents.map(event => Object.keys(event)[0]), ["Load", "Enter", "Return"]);

  const observed = {
    constructor: { state: project(saved), methods: methodsByDigest(methods), events: live.events },
    live: { result: { ty: call.ty, value: call.value }, state: project(call.resources[handle].Live), events: live.events },
    fresh: { result: { ty: replayed.ty, value: replayed.value }, state: project(replayed.resources[restoredHandle].Live), events: fresh.events },
  };

  return observed;
}

const { protocol, inputs } = JSON.parse(await Bun.stdin.text()) as {
  protocol: string; inputs: { source: { $hex: string }; entry_path: string };
};
strictEqual(protocol, "kink-implementation/6");
strictEqual(inputs.entry_path, entry);
const bytes = Buffer.from(inputs.source.$hex, "hex");
const original = Bun.spawnSync(["git", "show", `${await pinnedRevision()}:${sourceFile}`], { cwd: repository });
if (original.exitCode !== 0) throw Error(original.stderr.toString());
deepStrictEqual(bytes, Buffer.from(original.stdout));
let observation;
if (Bun.argv[2] === "--native") {
  const native = Bun.spawnSync([
    join(import.meta.dir, "../.native-oracle"), "--load-prefix",
  ], { stdin: bytes });
  if (native.exitCode !== 0) throw Error(native.stderr.toString());
  observation = JSON.parse(native.stdout.toString());
} else {
  const graph = await loadFixtureGraph({ ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] });
  observation = observePrefix(elaborateGraph(graph));
}
const diagnostic = JSON.stringify(observation, (_key, value) => {
  if (value === null || typeof value !== "object" || Array.isArray(value)) return value;
  return Object.fromEntries(Object.keys(value).sort().map(key => [key, value[key]]));
});
console.log(JSON.stringify({ end:"final", cells: { diagnostic }, readings: [] }));
