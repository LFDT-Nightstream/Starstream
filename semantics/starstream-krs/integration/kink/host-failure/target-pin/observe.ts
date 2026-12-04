import assert from "node:assert/strict";
import { join } from "node:path";
import { defaultOracle, fixture, oracleOverride, reference, sha256, sourceHashes } from "./provenance";

type NativeRun = {
  failure: { error: string; effect_frames: number } | null;
  next_error: string | null;
  effect_frames: number;
  events: number;
};
type Invocation = { outcome: "returned" | "unhandled-effect"; events: number; remaining_effect_scopes: number };
type Readings = { original: Invocation; freshHealthy: Invocation; freshProbe: Invocation };

const mode = Bun.argv[2];
assert.ok(mode === "native-snapshot" || mode === "native-invocations" || mode === "native-frames" ||
  mode === "guest-invocations" || mode === "guest-frames", "Unknown host failure projection");
const request = await Bun.stdin.text();
const { protocol, inputs } = JSON.parse(request) as {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, "reentry.star");
const source = Buffer.from(inputs.source.$hex, "hex");
assert.deepEqual(source, Buffer.from(await Bun.file(fixture).arrayBuffer()));
assert.equal(sha256(source), reference.fixture_sha256);

async function nativeRuns(): Promise<Record<string, NativeRun>> {
  const executable = oracleOverride ?? defaultOracle;
  const provenance = await Bun.file(executable + ".provenance.json").json();
  assert.equal(provenance.native_pin, reference.reference_revision, "Native observer revision differs from the target pin");
  assert.equal(provenance.observer_sha256, sha256(await Bun.file(executable).arrayBuffer()), "Native observer digest differs from its attestation");
  assert.deepEqual(provenance.source_hashes, await sourceHashes(), "Native observer sources differ from its attestation");

  const response = Bun.spawnSync([executable], { stdin: source });
  assert.equal(response.exitCode, 0, response.stderr.toString());
  return JSON.parse(response.stdout.toString());
}

function outcome(error: string | null) {
  if (error === null) return "returned";
  if (error.includes("effect not handled: hooks::reject[]")) return "unhandled-reject";
  if (error.includes("effect not handled: hooks::keep[]")) return "unhandled-keep";
  if (error.includes("cannot enter component instance")) return "refused-entry";
  throw new Error(error);
}

function nativeSnapshot(runs: Record<string, NativeRun>) {
  return {
    revision: reference.reference_revision,
    runs: Object.entries(runs).sort(([left], [right]) => left.localeCompare(right)).map(([name, run]) => ({
      name,
      initial_outcome: run.failure ? outcome(run.failure.error) : null,
      initial_effect_frames: run.failure?.effect_frames ?? null,
      continuation_outcome: outcome(run.next_error),
      cumulative_application_events: run.events,
      remaining_effect_frames: run.effect_frames,
    })),
  };
}

function nativeReadings(runs: Record<string, NativeRun>): Readings {
  const failed = runs.same_instance_healthy;
  const healthy = runs.fresh_store_healthy;
  const probe = runs.fresh_store_probe;
  assert.ok(failed.failure);
  assert.equal(outcome(failed.failure.error), "unhandled-reject");
  assert.equal(outcome(failed.next_error), "refused-entry");
  assert.equal(outcome(healthy.next_error), "returned");
  assert.equal(outcome(probe.next_error), "unhandled-keep");
  return {
    original: { outcome: "unhandled-effect", events: failed.events, remaining_effect_scopes: failed.failure.effect_frames },
    freshHealthy: { outcome: "returned", events: healthy.events, remaining_effect_scopes: healthy.effect_frames },
    freshProbe: { outcome: "unhandled-effect", events: probe.events, remaining_effect_scopes: probe.effect_frames },
  };
}

function guestReadings(): Readings {
  const response = Bun.spawnSync(["bun", join(import.meta.dir, "../observe.ts")], { stdin: Buffer.from(request) });
  assert.equal(response.exitCode, 0, response.stderr.toString());
  const answer = JSON.parse(response.stdout.toString());
  assert.equal(answer.end, "final");
  return JSON.parse(answer.cells.diagnostic);
}

function project(readings: Readings) {
  return Object.fromEntries(Object.entries(readings).map(([name, { outcome, events, remaining_effect_scopes }]) =>
    [name, mode.endsWith("-frames") ? remaining_effect_scopes : { outcome, events }]));
}

const observation = mode === "native-snapshot"
  ? nativeSnapshot(await nativeRuns())
  : project(mode.startsWith("native-") ? nativeReadings(await nativeRuns()) : guestReadings());
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
