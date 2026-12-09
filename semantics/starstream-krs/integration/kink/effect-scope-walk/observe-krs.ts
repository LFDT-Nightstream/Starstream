import { deepStrictEqual, ok } from "node:assert/strict";
import { isDeepStrictEqual } from "node:util";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../typecheck/run";

type Inputs = Pick<WorkspaceFixture, "source"> & { script: string };
type AbiEffect = { Abi: { abi: string; name: string } };
type Effect = AbiEffect | { Wit: { namespace: string; package: string; interface: string; name: string } };
type RoutedEffect = { effect: Effect; process: unknown };
type Declared = { Declared?: { kind: string; name: string } };
type GuestEvent = {
  Enter?: { process: unknown; target: Declared & { UtxoAbiMethod?: { name: string; owner: Declared } } };
  RaiseEffect?: RoutedEffect; EnterEffect?: RoutedEffect; ReturnEffect?: RoutedEffect; ResumeEffect?: RoutedEffect;
};
type Point = { rule: string; side: "before" | "after"; value?: Record<string, unknown> };
type Channel = { name: string; elements: Point[]; closed: "end" | "undefined" | null; open: unknown };
type SearchStep = "Skip" | { Enter: { effect: { $hex: string } } };

const cell = "guest.trace.instance_events";
const skip = "crate::runtime::effect::keep_searching";
const enter = "crate::runtime::effect::call_effect_handler";

function events(point: Point): GuestEvent[] {
  const recorded = point.value?.[cell];
  if (!Array.isArray(recorded)) throw new Error(`No typed instance events at ${point.rule}`);
  return recorded as GuestEvent[];
}

function effectBytes({ Abi: { abi, name } }: AbiEffect) {
  // Checked effect identities already carry the component interface spelling.
  return { $hex: new Bun.CryptoHasher("sha256").update(`${abi}#${name}`).digest("hex") };
}

function checkEffectRoutes(trace: GuestEvent[], script: string) {
  const process = (kind: string, name: string) => trace.find(({ Enter }) =>
    Enter?.target.Declared?.kind === kind && Enter.target.Declared.name === name)?.Enter?.process;
  const coordinator = process("Coordinator", script);
  const firstRaiser = trace.find(({ Enter }) => Enter?.target.UtxoAbiMethod?.owner.Declared?.name === "Raiser" &&
    Enter.target.UtxoAbiMethod.name === "ping")?.Enter?.process;
  const nestedRaiser = process("Constructor", "NestedRaiser::new") ?? coordinator;
  ok(coordinator && firstRaiser);
  const effect = (name: string) => ({ Abi: { abi: "effects", name } });
  const routed = trace.flatMap(({ RaiseEffect, EnterEffect, ReturnEffect, ResumeEffect }) => {
    const event = RaiseEffect ?? EnterEffect ?? ReturnEffect ?? ResumeEffect;
    if (!event) return [];
    const phase = RaiseEffect ? "raise" : EnterEffect ? "enter" : ReturnEffect ? "return" : "resume";
    return [[phase, event.effect, event.process]];
  });
  deepStrictEqual(routed, [
    ["raise", effect("ping"), firstRaiser],
    ["enter", effect("ping"), coordinator],
    ["raise", effect("nested"), nestedRaiser],
    ["enter", effect("nested"), coordinator],
    ["return", effect("nested"), coordinator],
    ["resume", effect("nested"), nestedRaiser],
    ["return", effect("ping"), coordinator],
    ["resume", effect("ping"), firstRaiser],
  ]);
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
const entry = "main.star";
const graph = await loadFixtureGraph({
  source: inputs.source, entry_path: entry, workspace: false, fixture_paths: [], fixture_sources: [],
});
const checked = checkGraph(graph);
if (checked.class !== "finished" || checked.cells.outcome !== "completed") {
  throw new Error(`Effect fixture did not typecheck (${checked.reason ?? checked.class})`);
}
const artifact = JSON.stringify(checked.cells.typed_module_graph);
const actions = JSON.stringify([{ CallExport: { name: inputs.script, arguments: [] } }]);
const result = Bun.spawnSync([
  Bun.env.KRS ?? "krs", "run", "--package", "starstream-interpret", "--definition", "run",
  "--observe", `${import.meta.dir}/observations.toml`, "--output", "observations",
  "--input", `PGM=${artifact}`, "--input", `ENTRY=${JSON.stringify(entry)}`,
  "--input", `ACTIONS=${actions}`,
], { cwd: packageDirectory, stdout: "pipe", stderr: "pipe" });
if (result.exitCode !== 0) throw new Error(result.stderr.toString());
const observed = parseExactJson(result.stdout.toString()) as { schema: string; channels: Channel[] };
if (observed.schema !== "krs-observations/1" ||
    observed.channels.some(({ closed, open }) => closed !== "end" || open !== null)) {
  throw new Error("The effect observations did not close");
}

const search = observed.channels.find(({ name }) => name === "search");
const completion = observed.channels.find(({ name }) => name === "completion");
if (!search || completion?.elements.length !== 1) throw new Error("The effect fixture did not finish");
const final = completion.elements[0];
const trace = events(final);
const searchSteps: SearchStep[] = [];
let instanceScopeSkips = 0;
let beforeSkip: GuestEvent[] | undefined;
for (const point of search.elements) {
  const current = events(point);
  deepStrictEqual(trace.slice(0, current.length), current, "A search observation must be a prefix of the completed trace");
  if (point.rule === skip && point.side === "before" && !beforeSkip) {
    beforeSkip = current;
  } else if (point.rule === skip && point.side === "after" && beforeSkip) {
    if (!isDeepStrictEqual(current.slice(0, beforeSkip.length), beforeSkip)) {
      throw new Error("Searching another scope changed prior instance events");
    }
    instanceScopeSkips += current.length - beforeSkip.length;
    searchSteps.push("Skip");
    beforeSkip = undefined;
  } else if (point.rule === enter && point.side === "after" && !beforeSkip) {
    const effect = current.at(-1)?.EnterEffect?.effect;
    if (!effect || !("Abi" in effect)) throw new Error("The handler entry has no declared effect");
    searchSteps.push({ Enter: { effect: effectBytes(effect) } });
  } else {
    throw new Error(`Unexpected effect checkpoint ${point.rule} ${point.side}`);
  }
}
if (beforeSkip) throw new Error("An effect scope skip did not finish");
deepStrictEqual(final.value?.["guest.effect_scopes"], []);
deepStrictEqual(final.value?.["guest.k"], { $seq: [] });
deepStrictEqual(final.value?.invocations, []);
checkEffectRoutes(trace, inputs.script);
if (Bun.argv.includes("--capture")) {
  console.log(JSON.stringify({
    search: search.elements.map(point => ({ rule: point.rule, side: point.side, events: events(point) })),
    events: trace,
  }));
  process.exit(0);
}
const instances = new Set(trace.flatMap(({ Enter }) =>
  Enter ? [JSON.stringify(Enter.process)] : [],
));
console.log(JSON.stringify({
  end: "final",
  cells: { search_steps: searchSteps, instances_traced: instances.size, instance_scope_skips: instanceScopeSkips },
  readings: [],
}));
