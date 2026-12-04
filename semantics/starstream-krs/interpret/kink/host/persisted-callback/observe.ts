import assert from "node:assert/strict";
import { parseExactJson, runDefinition } from "../../../../krs-run";
import { artifactPath, declaration, entry, get, handle, invoke, native, resource, snapshotPath, sourcePath } from "./fixture";

type Point = { point: number; value: number };
type Readback = Point | { error: string };
type Native = {
  seed: Point;
  scenarios: Record<string, {
    before: Point; after: Readback; error: string | null; reentry_error: string | null; dropped: boolean;
    effects: number; frames: number; events: number[];
  }>;
};
type Guest = {
  effect_scopes: unknown[];
  resources: { instances: Record<string, { LinkedInstance: {
    resource: unknown; storage: { value: number }; status: { Suspended: { frame: { Continuation: { point: number } } } };
  } }> };
  trace: {
    instance_events: Record<string, unknown>[];
    application_events: { Emit: { process: unknown; declaration: unknown; values: [number] } }[];
  };
};
type Inputs = {
  program: unknown; entry: string; hydrated: [{ Snapshot: {
    id: number; resource: unknown; storage: { value: number }; point: number;
  } }];
  invocations: ({ CallExport: { name: string } } | typeof get)[];
};
const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry, entry);
function schedule(invocations: Inputs["invocations"]) {
  const first = invocations[0];
  const scenario = first && "CallExport" in first ? first.CallExport.name : "fresh";
  assert.ok(scenario === "control" || scenario === "run" || scenario === "fresh");
  const repeats = scenario !== "fresh" && invocations.length === 3;
  const remaining = repeats ? [invoke("control"), get] : [get];
  assert.deepEqual(invocations, scenario === "fresh" ? [get] : [invoke(scenario), ...remaining]);
  const observationKey = repeats ? `${scenario}-then-control` : scenario;
  return { scenario, repeats, remaining, invocations, observationKey };
}
type Schedule = ReturnType<typeof schedule>;
const requested = schedule(inputs.invocations);
const [snapshot] = inputs.hydrated;
assert.deepEqual(inputs.hydrated, parseExactJson(await Bun.file(snapshotPath).text()));
assert.deepEqual(snapshot.Snapshot.resource, resource);
assert.equal(snapshot.Snapshot.id, handle);
const original = { point: snapshot.Snapshot.point, value: snapshot.Snapshot.storage.value };
const source = await Bun.file(sourcePath).bytes();
const sourceDigest = new Bun.CryptoHasher("sha256").update(source).digest("hex");
assert.equal((await Bun.file(artifactPath + ".sha256").text()).trim(), sourceDigest);
assert.deepEqual(inputs.program, parseExactJson(await Bun.file(artifactPath).text()));

function observeGuest({ scenario, repeats, remaining, invocations }: Schedule) {
  const end = runDefinition("starstream-interpret", "run", "--input", `PGM=${JSON.stringify(inputs.program)}`,
    "--input", `ENTRY=${JSON.stringify(entry)}`, "--input", `ACTIONS=${JSON.stringify(invocations)}`,
    "--input", `HYDRATED=${JSON.stringify(inputs.hydrated)}`);
  assert.equal(end.class, "finished");
  const { effect_scopes, resources, trace } = end.cells.guest as Guest;
  assert.deepEqual(effect_scopes, []);
  const { LinkedInstance: counter } = resources.instances[handle];
  assert.deepEqual(counter.resource, resource);
  const point = counter.status.Suspended.frame.Continuation.point;
  const value = counter.storage.value;
  const events = trace.application_events.map(({ Emit }, index) => {
    assert.deepEqual(Emit.declaration, { AbiEvent: { module: entry, abi: "Hooks", name: "Log" } });
    const second = repeats && scenario === "control" && index >= 3;
    assert.deepEqual(Emit.process, { Coordinator: { declaration: declaration("Coordinator", scenario), id: Number(second) } });
    assert.equal(Emit.values.length, 1);
    return Emit.values[0];
  });
  const flow = trace.instance_events;
  const kinds = flow.map(event => Object.keys(event)[0]);
  const activations = flow.flatMap(({ Enter }) => {
    const process = (Enter as { process: { Coordinator?: { id: number } } } | undefined)?.process;
    return process?.Coordinator ? [process.Coordinator.id] : [];
  });
  assert.equal(kinds[0], "Load");
  assert.deepEqual(flow[0].Load, {
    handle, resource, storage: { value: original.value },
    methods: { Method: { name: "set", rest: { Method: { name: "get", rest: "End" } } } },
  });
  if (scenario !== "fresh") {
    const write = kinds.indexOf("Write");
    assert.ok(write > 0 && write < kinds.indexOf("EnterEffect"));
    assert.deepEqual(flow[write].Write, { handle, field: "value", value: 17 });
  }

  if (scenario === "run") {
    assert.equal(end.cells.outcome, "trap");
    assert.deepEqual(end.cells.guest_outcome, { Trapped: { kind: "unhandled-effect" } });
    assert.deepEqual(kinds.slice(-3), ["EnterEffect", "RaiseEffect", "Trap"]);
    assert.deepEqual(end.cells.invocations, remaining);
    assert.deepEqual(activations, [0]);
    assert.deepEqual(end.cells.resource_call_results, []);
    assert.deepEqual({ point, value }, { point: original.point, value: 17 });
    return { outcome: "unhandled-effect", events, original, ...(repeats && { followup: "unentered" }) };
  }

  assert.equal(end.cells.outcome, "completed");
  const results = end.cells.resource_call_results as { Returned: { ty: string; value: number } }[];
  assert.equal(results.length, 1);
  const [getter] = results;
  assert.equal(getter.Returned.ty, "I64");
  assert.equal(getter.Returned.value, value);
  assert.deepEqual(end.cells.invocations, []);
  if (scenario === "control") {
    assert.deepEqual(kinds.slice(-6), ["ReturnEffect", "ResumeEffect", "CloseEffectScope", "Return", "Enter", "Return"]);
    assert.deepEqual(activations, repeats ? [0, 1] : [0]);
  } else {
    assert.deepEqual(kinds, ["Load", "Enter", "Return"]);
  }
  return { outcome: "returned", events, original, after: { point, value }, ...(repeats && { followup: "returned" }) };
}

const completionOracle = Bun.env.STARSTREAM_COMPLETION_PERSISTED_CALLBACK_ORACLE;
async function nativeScenarios(): Promise<Native> {
  if (completionOracle) {
    const { verifyCompletionObserver } = await import("./completion");
    await verifyCompletionObserver(completionOracle);
  }
  const execution = Bun.spawnSync([completionOracle ?? native], { stdin: Buffer.from(source), stdout: "pipe", stderr: "pipe" });
  assert.equal(execution.exitCode, 0, execution.stderr.toString());
  return JSON.parse(execution.stdout.toString()) as Native;
}

function observeNative(result: Native, { scenario, repeats, observationKey }: Schedule) {
  const observed = result.scenarios[observationKey];
  assert.deepEqual(result.seed, original);
  assert.deepEqual(observed.before, original);
  assert.equal(observed.frames, 0);
  assert.equal(observed.dropped, false);
  if (scenario === "run") {
    assert.match(observed.error ?? "", /effect not handled: hooks::reject\[\]/);
    assert.equal(observed.effects, completionOracle ? 0 : 1);
    assert.ok("error" in observed.after);
    assert.match(observed.after.error, /cannot enter component instance/);
    if (repeats) assert.match(observed.reentry_error ?? "", /cannot enter component instance/);
    return { outcome: "unhandled-effect", events: observed.events, original: observed.before,
      ...(repeats && { followup: "unentered" }) };
  }
  assert.equal(observed.error, null);
  assert.equal(observed.reentry_error, null);
  assert.equal(observed.effects, 0);
  assert.ok(!("error" in observed.after));
  return { outcome: "returned", events: observed.events, original: observed.before, after: observed.after,
    ...(repeats && { followup: "returned" }) };
}

const mode = Bun.argv[2];
assert.ok(mode === "guest" || mode === "native");
const nativeRuns = mode === "native" ? await nativeScenarios() : undefined;
const observe = (planned: Schedule) => nativeRuns ? observeNative(nativeRuns, planned) : observeGuest(planned);
const observation = observe(requested);
// The native probe's independent stores run these three entries in this order.
// Each guest run starts from the same checked checkpoint and a new activation.
const recovery = requested.scenario === "run" && requested.repeats ? {
  rejected: observe(schedule([invoke("run"), get])),
  freshRead: observe(schedule([get])),
  freshRepeat: observe(schedule([invoke("control"), invoke("control"), get])),
} : undefined;
console.log(JSON.stringify({
  end: "final", cells: { observations: [JSON.stringify({ sourceDigest, ...observation, ...(recovery && { recovery }) })] },
  readings: [],
}));
