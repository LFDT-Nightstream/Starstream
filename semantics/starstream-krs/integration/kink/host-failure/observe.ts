import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { join } from "node:path";
import { invokeExport, interpretProgram } from "../../../interpret/run";
import { elaborateGraph } from "../../../typecheck/run";
import { loadModuleGraph } from "../../../syntax/module-graph";

const entry = "reentry.star";
const sourcePath = join(import.meta.dir, entry);

type Result = { outcome: "returned" | "unhandled-effect"; events: number; remaining_effect_scopes: number };
type NativeRun = {
  first_instance: string;
  second_instance: string;
  failure: { error: string; instance_frames: number; effect_frames: number } | null;
  next_error: string | null;
  instance_frames: number;
  effect_frames: number;
  events: number;
};

function native(source: Buffer) {
  const executable = Bun.env.STARSTREAM_NATIVE_REENTRY_ORACLE ?? join(import.meta.dir, ".native-oracle");
  const result = Bun.spawnSync([executable], { stdin: source });
  if (!result.success) throw new Error(result.stderr.toString());
  const runs = JSON.parse(result.stdout.toString()) as Record<string, NativeRun>;

  const failed = runs.same_instance_healthy;
  ok(failed.failure);
  strictEqual(failed.failure.instance_frames, 0);
  strictEqual(failed.failure.effect_frames, 0);
  for (const name of ["same_instance_healthy", "new_instance_healthy", "new_instance_probe", "new_instance_probe_after_explicit_clear"]) {
    const run = runs[name];
    strictEqual(run.next_error?.includes("cannot enter component instance"), true, name);
    strictEqual(run.events, 0, name);
    strictEqual(run.effect_frames, 0, name);
  }
  strictEqual(runs.new_instance_healthy.first_instance === runs.new_instance_healthy.second_instance, false);
  strictEqual(runs.fresh_store_healthy.effect_frames, 0);
  strictEqual(runs.fresh_store_probe.effect_frames, 0);

  function observed(error: string | null, events: number, remaining_effect_scopes: number, effect?: string): Result {
    if (error === null) return { outcome: "returned", events, remaining_effect_scopes };
    if (!effect || !error.includes(`effect not handled: hooks::${effect}[]`)) throw new Error(error);
    return { outcome: "unhandled-effect", events, remaining_effect_scopes };
  }

  return {
    original: observed(failed.failure.error, failed.events, failed.failure.effect_frames, "reject"),
    freshHealthy: observed(runs.fresh_store_healthy.next_error, runs.fresh_store_healthy.events,
      runs.fresh_store_healthy.effect_frames),
    freshProbe: observed(runs.fresh_store_probe.next_error, runs.fresh_store_probe.events,
      runs.fresh_store_probe.effect_frames, "keep"),
  };
}

type GuestEnd = ReturnType<typeof invokeExport>;
type GuestCells = {
  outcome: string;
  guest_outcome: { Trapped?: { kind: string } };
  guest: {
    effect_scopes: unknown[];
    trace: { application_events: unknown[]; instance_events: object[] };
  };
  invocations: unknown[];
};

function observedGuest(end: GuestEnd): Result {
  strictEqual(end.class, "finished");
  const { outcome, guest_outcome, guest } = end.cells as GuestCells;
  deepStrictEqual(guest.effect_scopes, []);
  const events = guest.trace.application_events.length;
  const remaining_effect_scopes = guest.effect_scopes.length;
  if (outcome === "completed") return { outcome: "returned", events, remaining_effect_scopes };
  strictEqual(outcome, "trap");
  strictEqual(guest_outcome.Trapped?.kind, "unhandled-effect");
  strictEqual(guest.trace.instance_events.some((event) => "EnterEffect" in event), false);
  return { outcome: "unhandled-effect", events, remaining_effect_scopes };
}

function guest() {
  const artifact = elaborateGraph(loadModuleGraph(sourcePath));
  function invoke(name: string) {
    return invokeExport(artifact, { contract: entry, name, arguments: [] });
  }
  const healthy = { CallExport: { name: "healthy", arguments: [] } };
  const queue = interpretProgram(artifact, [
    { CallExport: { name: "fail_under_handler", arguments: [] } },
    healthy,
  ], entry);
  const original = observedGuest(queue);
  deepStrictEqual(queue.cells.invocations, [healthy]);

  return {
    original,
    freshHealthy: observedGuest(invoke("healthy")),
    freshProbe: observedGuest(invoke("probe")),
  };
}

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string };
};
strictEqual(protocol, "kink-implementation/6");
strictEqual(inputs.entry_path, entry);
const source = Buffer.from(inputs.source.$hex, "hex");
deepStrictEqual(source, Buffer.from(await Bun.file(sourcePath).arrayBuffer()));
const readings = Bun.argv[2] === "--native" ? native(source) : guest();
console.log(JSON.stringify({
  end: "final",
  cells: { diagnostic: JSON.stringify(readings) },
  readings: [],
}));
