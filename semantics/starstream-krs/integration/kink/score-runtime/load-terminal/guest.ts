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
type Storage = { chips: number; mult: number };
type TerminalCheckpoint = { Checkpoint: { resource: Declaration; storage: Storage } };
type TerminalReading = { completion: number; handle: number; checkpoint: TerminalCheckpoint };
type ResourceView = { Live: Checkpoint } | { Retired: { resource: Declaration } };
type Result = { ty: unknown; value: unknown; resources: Record<string, ResourceView> };

const active = await Bun.file(join(import.meta.dir, "../load-active/actions.json")).json() as Action[];
const getters = [{ name: "get_chips", arguments: [] }, { name: "get_mult", arguments: [] }];
const declared = (kind: string, name: string) => ({ Declared: { module: entry, kind, name } });
const resource = declared("Utxo", "ScoreProgress");
const construct = { ConstructResource: { target: declared("Constructor", "ScoreProgress::new"), arguments: [] } };
const method = ({ name, arguments: args }: Action, handle: number) => ({
  CallResourceMethod: { handle, target: declared("Method", `ScoreProgress::${name}`), arguments: args },
});
const restore = (handle: number, checkpoint: TerminalCheckpoint) => ({ RestoreTerminalResource: { handle, checkpoint } });

export const liveActions = [construct, ...[...active, ...getters].map(action => method(action, 0))];
export const replayActions = (index: number, checkpoint: TerminalCheckpoint) => [restore(17, checkpoint), method(getters[index], 17)];

export async function pinnedSource() {
  const revision = await pinnedRevision();
  const original = Bun.spawnSync(["git", "show", `${revision}:${sourceFile}`], { cwd: repository });
  if (original.exitCode !== 0) throw new Error(original.stderr.toString());
  const bytes = Buffer.from(original.stdout);
  deepStrictEqual(Buffer.from(await Bun.file(join(repository, sourceFile)).arrayBuffer()), bytes);
  return bytes;
}

export async function checkGraph(source: Buffer) {
  const graph = await loadFixtureGraph({
    source: { $hex: source.toString("hex") }, entry_path: entry,
    workspace: false, fixture_paths: [], fixture_sources: [],
  });
  return elaborateGraph(graph) as CheckedGraph;
}

function run(artifact: CheckedGraph, actions: unknown[], hydrated: unknown[] = []) {
  return runDefinition("starstream-interpret", "run", "--input", `PGM=${JSON.stringify(artifact)}`,
    "--input", `ENTRY=${JSON.stringify(entry)}`, "--input", `ACTIONS=${JSON.stringify(actions)}`,
    "--input", `HYDRATED=${JSON.stringify(hydrated)}`);
}

function completed(end: ReturnType<typeof run>, count: number) {
  strictEqual(end.class, "finished", end.reason ?? "Expected completed score run");
  strictEqual(end.cells.outcome, "completed");
  const results = (end.cells.resource_call_results as { Returned: Result }[]).map(({ Returned }) => Returned);
  strictEqual(results.length, count);
  const terminal = (end.cells.host_terminal_readings as { Observed: TerminalReading }[]).map(({ Observed }) => Observed);
  const trace = hostExecutionTrace(end.cells);
  return { results, terminal, trace };
}

function terminalStorage({ Checkpoint: { resource: owner, storage } }: TerminalCheckpoint) {
  deepStrictEqual(owner, resource);
  deepStrictEqual(Object.keys(storage).sort(), ["chips", "mult"]);
  return storage;
}

export function liveTerminal(artifact: CheckedGraph) {
  const live = completed(run(artifact, liveActions), liveActions.length);
  deepStrictEqual(live.terminal.map(({ completion, handle }) => [completion, handle]),
    [[active.length, 0], [active.length + 1, 0], [active.length + 2, 0]]);
  const finish = live.terminal[0];
  deepStrictEqual(live.results[finish.completion].resources[0], { Retired: { resource } });
  return live;
}

function terminalResult(result: Result, observed: TerminalReading, handle: number) {
  deepStrictEqual(Object.keys(result.resources), [String(handle)]);
  deepStrictEqual(result.resources[handle], { Retired: { resource } });
  strictEqual(observed.handle, handle);
  return { result: { ty: result.ty, value: result.value }, storage: terminalStorage(observed.checkpoint) };
}

export async function observeTerminal(source: Buffer) {
  const artifact = await checkGraph(source);
  const live = liveTerminal(artifact);
  const calls = getters.map(({ name }, index) => {
    const previous = live.terminal[index].checkpoint;
    const replay = completed(run(artifact, replayActions(index, previous)), 1);
    strictEqual(replay.terminal.length, 1);
    strictEqual(replay.terminal[0].completion, 0);
    deepStrictEqual(replay.trace.instance_events.map(event => Object.keys(event)[0]), ["Enter", "Return"]);
    deepStrictEqual(replay.trace.application_events, []);
    const observed = live.terminal[index + 1];
    const liveResult = terminalResult(live.results[observed.completion], observed, 0);
    const freshResult = terminalResult(replay.results[0], replay.terminal[0], 17);
    deepStrictEqual(liveResult, freshResult);
    return { name, live: liveResult, fresh: freshResult, fresh_event_count: replay.trace.application_events.length };
  });

  await checkSourceRejections(source, live);

  return { checkpoint: terminalStorage(live.terminal[0].checkpoint), calls, live_events: live.trace.application_events.map(eventProjection(artifact)) };
}

async function checkSourceRejections(source: Buffer, live: ReturnType<typeof liveTerminal>) {
  // These derived control exports exercise source entry and dispatch independently of the native pair.
  const shim = Buffer.from(`
script fn read_score(prog: ScoreProgress) -> u64 { prog.get_chips() }
script fn finish_then_read(prog: ScoreProgress) -> u64 { prog.finish(); prog.get_chips() }
script fn finish_score(prog: ScoreProgress) { prog.finish(); }
`);
  const artifact = await checkGraph(Buffer.concat([source, shim]));
  const callExport = (name: string, id: number) =>
    ({ CallExport: { name, arguments: [{ Handle: { id, resource } }] } });
  const terminal = live.terminal[0].checkpoint;

  const sourceArgument = run(artifact, [restore(17, terminal), callExport("read_score", 17)]);
  strictEqual(sourceArgument.class, "refused");
  strictEqual(sourceArgument.reason, "invalid-export-arguments");

  const sourceMethod = run(artifact, [construct, callExport("finish_then_read", 0)]);
  strictEqual(sourceMethod.class, "finished");
  deepStrictEqual(sourceMethod.cells.guest_outcome, { Trapped: { kind: "unavailable-resource-method" } });

  const beforeFinish = live.results[active.length - 1].resources[0];
  ok("Live" in beforeFinish);
  const { methods: _, ...saved } = beforeFinish.Live;
  const unretained = run(artifact, [callExport("finish_score", 17), method(getters[0], 17)],
    [{ Snapshot: { id: 17, ...saved } }]);
  strictEqual(unretained.class, "refused");
  strictEqual(unretained.reason, "invalid-host-method");
}
