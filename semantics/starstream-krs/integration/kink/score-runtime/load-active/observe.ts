import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { join } from "node:path";
import { runDefinition } from "../../../../krs-run";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import type { Checkpoint } from "../../handoffs/guest-transaction";
import type { Declaration } from "../../handoffs/interleave";
import { entry, pinnedRevision, repository, sourceFile } from "../fixture";
import { eventProjection, hostExecutionTrace, type CheckedGraph } from "../guest-observation";

type Action = { name: string; arguments: number[] };
type ResourceView = { Live: Checkpoint } | { Retired: { resource: Declaration } };
type Result = { ty: unknown; value: unknown; resources: Record<string, ResourceView> };

const actions = await Bun.file(join(import.meta.dir, "actions.json")).json() as Action[];
const resource = { Declared: { module: entry, kind: "Utxo", name: "ScoreProgress" } };
const construct = {
  ConstructResource: {
    target: { Declared: { module: entry, kind: "Constructor", name: "ScoreProgress::new" } },
    arguments: [],
  },
};

function method(action: Action, handle: number) {
  return { CallResourceMethod: {
    handle,
    target: { Declared: { module: entry, kind: "Method", name: `ScoreProgress::${action.name}` } },
    arguments: action.arguments,
  } };
}

function run(artifact: unknown, actions: unknown[], hydrated: unknown[] = []) {
  const end = runDefinition("starstream-interpret", "run", "--input", `PGM=${JSON.stringify(artifact)}`,
    "--input", `ENTRY=${JSON.stringify(entry)}`, "--input", `ACTIONS=${JSON.stringify(actions)}`,
    "--input", `HYDRATED=${JSON.stringify(hydrated)}`);
  strictEqual(end.class, "finished", `Unexpected run ${end.reason ?? end.class}`);
  strictEqual(end.cells.outcome, "completed");
  const results = (end.cells.resource_call_results as { Returned: Result }[]).map(({ Returned }) => Returned);
  strictEqual(results.length, actions.length);
  const trace = hostExecutionTrace(end.cells);
  return { results, trace };
}

function checkpoint({ point, storage }: Checkpoint) {
  deepStrictEqual(Object.keys(storage).sort(), ["chips", "mult"]);
  return { point, storage };
}

function methodsByDigest(methods: Checkpoint["methods"]) {
  const hashes = [];
  while (methods !== "End") {
    const digest = Buffer.from(new Bun.CryptoHasher("sha256").update(methods.Method.name).digest());
    hashes.push([0, 8, 16, 24].map(offset => digest.readBigUInt64LE(offset).toString()));
    methods = methods.Method.rest;
  }
  return hashes;
}

function observeResult({ ty, value, resources }: Result, handle: number) {
  deepStrictEqual(Object.keys(resources), [String(handle)]);
  const view = resources[handle];
  ok(view, "Expected one score resource");
  if ("Live" in view) {
    deepStrictEqual(view.Live.resource, resource);
    return { result: { ty, value }, state: { status: "active", checkpoint: checkpoint(view.Live) } };
  }
  deepStrictEqual(view.Retired.resource, resource);
  return { result: { ty, value }, state: { status: "retired" } };
}

function observeActive(artifact: CheckedGraph) {
  const projectEvent = eventProjection(artifact);
  const live = run(artifact, [construct, ...actions.map(action => method(action, 0))]);
  const [constructed, ...results] = live.results;
  deepStrictEqual(constructed.ty, { Resource: { declaration: resource } });
  deepStrictEqual(constructed.value, { Handle: { id: 0, resource } });
  deepStrictEqual(Object.keys(constructed.resources), ["0"]);
  const initial = constructed.resources[0];
  ok("Live" in initial);
  const constructor = { checkpoint: checkpoint(initial.Live), methods: methodsByDigest(initial.Live.methods) };
  const calls = actions.map((action, index) => {
    const prior = live.results[index].resources[0];
    ok("Live" in prior, "Every call in this prefix starts at a suspension");
    const { methods, ...saved } = prior.Live;
    deepStrictEqual(methods, initial.Live.methods);
    const handle = 17;
    const fresh = run(artifact, [method(action, handle)], [{ Snapshot: { id: handle, ...saved } }]);
    const [restored] = fresh.trace.instance_events;
    ok("Load" in restored);
    strictEqual(restored.Load.handle, handle);
    deepStrictEqual(restored.Load.resource, resource);
    deepStrictEqual(restored.Load.storage, saved.storage);
    deepStrictEqual(restored.Load.methods, methods);
    const freshResult = observeResult(fresh.results[0], handle);
    const liveResult = observeResult(results[index], 0);
    deepStrictEqual(freshResult, liveResult);
    return { ...action, live: liveResult, fresh: freshResult, fresh_events: fresh.trace.application_events.map(projectEvent) };
  });
  return { constructor, calls, live_events: live.trace.application_events.map(projectEvent) };
}

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string };
};
strictEqual(protocol, "kink-implementation/6");
strictEqual(inputs.entry_path, entry);
const bytes = Buffer.from(inputs.source.$hex, "hex");
const original = Bun.spawnSync(["git", "show", `${await pinnedRevision()}:${sourceFile}`], { cwd: repository });
if (original.exitCode !== 0) throw new Error(original.stderr.toString());
deepStrictEqual(bytes, Buffer.from(original.stdout));

let observation;
if (Bun.argv[2] === "--native") {
  const native = Bun.spawnSync([join(import.meta.dir, "../.native-oracle"), "--load-active"], { stdin: bytes });
  if (native.exitCode !== 0) throw new Error(native.stderr.toString());
  const { constructor: { events, ...constructor }, ...history } = JSON.parse(native.stdout.toString());
  deepStrictEqual(events, []);
  observation = { constructor, ...history };
} else {
  const graph = await loadFixtureGraph({ ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] });
  observation = observeActive(elaborateGraph(graph) as CheckedGraph);
}
const diagnostic = JSON.stringify(observation, (_key, value) => {
  if (value === null || typeof value !== "object" || Array.isArray(value)) return value;
  return Object.fromEntries(Object.keys(value).sort().map(key => [key, value[key]]));
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
