import assert from "node:assert/strict";
import { join } from "node:path";
import { action, artifactPath, digest, entries, native, sources, workspace, type Entry } from "./fixture";

const { parseExactJson } = await import(join(workspace, "krs-run.ts"));
const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { program: unknown; entry: Entry; invocations: [typeof action] };
};
assert.equal(protocol, "kink-implementation/6");
const id = entries.indexOf(inputs.entry);
assert.ok(id >= 0);
assert.deepEqual(inputs.invocations, [action]);
const entry = inputs.entry;
const bytes = (await sources())[id];
const sourceDigest = digest(bytes);
const artifact = artifactPath(entry);
assert.equal((await Bun.file(artifact + ".sha256").text()).trim(), sourceDigest);
assert.deepEqual(inputs.program, parseExactJson(await Bun.file(artifact).text()));
const rejected = id === 1;

type Methods = "End" | { Method: { name: string; rest: Methods } };
type Point = { point: number; value: number };
type Resource = { LinkedInstance: {
  resource: unknown;
  status: { Suspended: { frame: { Continuation: { point: number; methods: Methods } } } };
  storage: { value: number };
} };
type Terminal = { Trapped?: { kind: string }; Returned?: {
  ty: string; value: string; resources: Record<string, { Live: { point: number; storage: { value: number }; methods: Methods } }>;
} };
type Guest = { resources: { instances: Record<string, Resource> }; effect_scopes: unknown[];
  trace: { instance_events: (Record<string, unknown> & { Write?: { value: number } })[]; application_events: { Emit: {
    process: unknown; declaration: unknown; values: [number];
  } }[] };
};
type Observation = {
  outcome: "returned" | "unhandled-effect";
  events: { abi: string; name: string; value: number }[];
  stagedMethods: string[];
  returnedStorage?: Point;
};
function methodNames(method: Methods) {
  const names: string[] = [];
  while (method !== "End") {
    names.push(method.Method.name);
    method = method.Method.rest;
  }
  return names;
}

async function observeGuest(): Promise<Observation> {
  const { interpretProgram } = await import(join(workspace, "interpret/run.ts"));
  const end = interpretProgram(inputs.program, inputs.invocations, entry);
  assert.equal(end.class, "finished", end.reason);
  assert.equal(end.cells.outcome, rejected ? "trap" : "completed");
  const guest = end.cells.guest as Guest;
  const result = end.cells.guest_outcome as Terminal;
  assert.deepEqual(guest.effect_scopes, []);
  assert.deepEqual(Object.keys(guest.resources.instances), ["0"]);
  const { LinkedInstance: resource } = guest.resources.instances["0"];
  assert.deepEqual(resource.resource, { Declared: { module: entry, kind: "Utxo", name: "Counter" } });
  const { point, methods } = resource.status.Suspended.frame.Continuation;
  const stagedMethods = methodNames(methods);
  assert.deepEqual(stagedMethods, ["set", "get"]);
  assert.equal(resource.storage.value, 17);
  assert.equal(point, 1);

  const process = { Coordinator: { id: 0, declaration: { Declared: { module: entry, kind: "Coordinator", name: "run" } } } };
  const effect = (name: string) => ({ Abi: { abi: "hooks", name } });
  const flow = guest.trace.instance_events;
  const stateWrites = flow.filter(({ Write }) => Write).map(({ Write }) => Write);
  assert.deepEqual(stateWrites, [{ field: "value", handle: 0, value: 7 }, { field: "value", handle: 0, value: 17 }]);
  const callbacks = flow.flatMap(event => Object.entries(event).filter(([kind]) =>
    ["OpenEffectScope", "RaiseEffect", "EnterEffect", "ReturnEffect", "ResumeEffect", "CloseEffectScope", "Trap"].includes(kind)));
  const phases: [string, unknown][] = [
    ["OpenEffectScope", { process, effects: [effect("change")] }],
    ["RaiseEffect", { process, effect: effect("change"), arguments: [] }],
    ["EnterEffect", { process, effect: effect("change"), arguments: [] }],
  ];
  if (rejected) phases.push(
    ["RaiseEffect", { process, effect: effect("reject"), arguments: [] }],
    ["Trap", { process, kind: "unhandled-effect" }],
  );
  else phases.push(
    ["ReturnEffect", { process, effect: effect("change"), ty: "Unit", value: "Unit" }],
    ["ResumeEffect", { process, effect: effect("change"), ty: "Unit", value: "Unit" }],
    ["CloseEffectScope", { process }],
  );
  assert.deepEqual(callbacks, phases);
  const write = flow.findIndex(({ Write }) => Write?.value === 17);
  assert.ok(flow.findIndex(({ EnterEffect }) => EnterEffect) < write);
  assert.ok(write < flow.findIndex(({ Trap, ReturnEffect }) => Trap || ReturnEffect));

  const events = guest.trace.application_events.map(({ Emit }) => {
    assert.deepEqual(Emit.process, process);
    assert.deepEqual(Emit.declaration, { AbiEvent: { module: entry, abi: "Hooks", name: "Log" } });
    assert.equal(Emit.values.length, 1);
    return { abi: "hooks", name: "log", value: Emit.values[0] };
  });
  if (rejected) {
    assert.deepEqual(result, { Trapped: { kind: "unhandled-effect" } });
    return { outcome: "unhandled-effect", events, stagedMethods };
  }
  assert.equal(result.Returned?.ty, "Unit");
  assert.equal(result.Returned?.value, "Unit");
  const retained = result.Returned?.resources["0"]?.Live;
  assert.ok(retained);
  assert.deepEqual({ point: retained.point, storage: retained.storage, methods: retained.methods },
    { point, storage: resource.storage, methods });
  return { outcome: "returned", events, stagedMethods, returnedStorage: { point: retained.point, value: retained.storage.value } };
}

function observeNative(): Observation {
  const observed = Bun.spawnSync([native], { stdin: Buffer.from(bytes), stdout: "pipe", stderr: "pipe" });
  assert.equal(observed.exitCode, 0, observed.stderr.toString());
  const result = JSON.parse(observed.stdout.toString()) as {
    error: string | null; events: Observation["events"]; instance_frames: number;
    effect_frames: { id: number; owner_is_raiser: boolean; registers_change_only: boolean }[];
    staged_resource: { methods: string[]; dropped: boolean; same_component_instance: boolean; storage: Point | { error: string } };
  };
  const { methods, storage, dropped, same_component_instance } = result.staged_resource;
  assert.deepEqual(methods, ["set", "get"]);
  assert.equal(dropped, false);
  assert.equal(same_component_instance, false);
  assert.equal(result.instance_frames, 0);
  if (rejected) {
    assert.match(result.error ?? "", /effect not handled: hooks::reject\[\]/);
    assert.deepEqual(result.effect_frames, [{ id: 1, owner_is_raiser: true, registers_change_only: true }]);
    assert.ok("error" in storage);
    assert.match(storage.error, /cannot enter component instance/);
    return { outcome: "unhandled-effect", events: result.events, stagedMethods: methods };
  }
  assert.equal(result.error, null);
  assert.deepEqual(result.effect_frames, []);
  assert.ok(!("error" in storage));
  return { outcome: "returned", events: result.events, stagedMethods: methods, returnedStorage: storage };
}

const mode = Bun.argv[2];
assert.ok(mode === "guest" || mode === "native");
const observation = mode === "guest" ? await observeGuest() : observeNative();
console.log(JSON.stringify({ end: "final", cells: { observations: [JSON.stringify({ sourceDigest, ...observation })] }, readings: [] }));
