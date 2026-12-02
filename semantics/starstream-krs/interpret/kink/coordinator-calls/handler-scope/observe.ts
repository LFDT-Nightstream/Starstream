import assert from "node:assert/strict";
import { join } from "node:path";
import { action, definitions, digest, entry, packageDirectory, sources } from "./fixture";

type Step = { event: string; frame_id?: number; effect?: number[] };
type Receiver = { Coordinator: { id: number; declaration: { Declared: { module: string; name: string } } } };
type GuestEvent = {
  Enter?: { process: Receiver };
  OpenEffectScope?: { process: Receiver; effects: { Abi: { abi: string; name: string } }[] };
  CloseEffectScope?: { process: Receiver };
} & Record<string, { process?: Receiver; caller?: Receiver }>;
type ScopeMark = { kind: "open"; before: number; effects: string[] } | { kind: "close"; before: number };
type NativeCapture = {
  entry: string; export: string; arguments: unknown[]; entry_statement: unknown;
  steps: Step[]; histories: Step[][]; projected: unknown;
};

const hostSteps = new Set(["begin_execution", "finalize_coordinator", "finish_transaction"]);
function effectBytes(words: number[]) {
  assert.equal(words.length, 8);
  const bytes = Buffer.alloc(32);
  words.forEach((word, index) => bytes.writeUInt32LE(word, 4 * index));
  return bytes.toString("hex");
}

function nativeScope(steps: Step[]): ScopeMark[] {
  const observations: ScopeMark[] = [];
  let before = 0;
  let open: { frame: number; effect: number[] } | undefined;
  for (const [index, step] of steps.entries()) {
    switch (step.event) {
      case "push_effect_handler_frame": {
        assert.equal(open, undefined);
        assert.ok(step.frame_id !== undefined);
        const register = steps[index + 1];
        assert.equal(register?.event, "add_effect_handler");
        assert.ok(register.effect);
        open = { frame: step.frame_id, effect: register.effect };
        observations.push({ kind: "open", before, effects: [effectBytes(register.effect)] });
        break;
      }
      case "add_effect_handler":
        assert.equal(steps[index - 1]?.event, "push_effect_handler_frame");
        break;
      case "enter_effect_handler":
        assert.ok(open);
        assert.equal(step.frame_id, open.frame);
        assert.deepEqual(step.effect, open.effect);
        before++;
        break;
      case "pop_effect_handler_frame":
        assert.ok(open);
        open = undefined;
        observations.push({ kind: "close", before });
        break;
      default:
        if (!hostSteps.has(step.event)) before++;
    }
  }
  assert.equal(open, undefined);
  return observations;
}

function guestScope(events: GuestEvent[], owner: Receiver): ScopeMark[] {
  const observations: ScopeMark[] = [];
  let before = 0;
  for (const event of events) {
    if (event.OpenEffectScope) {
      assert.deepEqual(event.OpenEffectScope.process, owner);
      const effects = event.OpenEffectScope.effects.map(({ Abi }) =>
        new Bun.CryptoHasher("sha256").update(`${Abi.abi}#${Abi.name}`).digest("hex"));
      observations.push({ kind: "open", before, effects });
    } else if (event.CloseEffectScope) {
      assert.deepEqual(event.CloseEffectScope.process, owner);
      observations.push({ kind: "close", before });
    } else {
      before++;
    }
  }
  return observations;
}

function captureNative(): NativeCapture {
  const native = Bun.env.STARSTREAM_COORDINATOR_SCOPE_ORACLE ?? join(import.meta.dir, ".native-oracle");
  const wire = (bytes: Buffer) => ({ $hex: bytes.toString("hex") });
  const files = [...sources].filter(([name]) => name !== entry);
  const input = sources.get(entry);
  assert.ok(input);
  const result = Bun.spawnSync([native, "--coordinator-calls"], { stdin: Buffer.from(JSON.stringify({
    protocol: "kink-implementation/6", inputs: {
      source: wire(input), entry_path: entry, workspace: true,
      fixture_paths: files.map(([name]) => name), fixture_sources: files.map(([, bytes]) => wire(bytes)),
      invocations: [{ entry, export: definitions.componentExport(action.CallExport.name), arguments: action.CallExport.arguments }],
    },
  })), stdout: "pipe", stderr: "pipe" });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const [raw, ...rest] = JSON.parse(result.stdout.toString()) as NativeCapture[];
  assert.deepEqual(rest, []);
  assert.equal(raw.entry, entry);
  assert.equal(raw.export, "effect-main");
  assert.deepEqual(raw.arguments, []);
  return raw;
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: {
  entry: string; invocations: [typeof action]; program: unknown;
} };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry, entry);
assert.deepEqual(inputs.invocations, [action]);
assert.ok(inputs.program);
assert.equal((await Bun.file(join(import.meta.dir, "generated/source-sha256")).text()).trim(), digest);

const mode = Bun.argv[2];
let observation;
if (mode === "guest") {
  const [{ interpretProgram }, { project }] = await Promise.all([
    import(join(packageDirectory, "interpret/run.ts")),
    import(join(packageDirectory, "interpret/kink/coordinator-calls/project.ts")),
  ]);
  const guest = interpretProgram(inputs.program, inputs.invocations, entry);
  assert.equal(guest.class, "finished");
  assert.equal(guest.cells.outcome, "completed");
  assert.deepEqual(guest.cells.guest.effect_scopes, []);
  const events = guest.cells.guest.trace.instance_events as GuestEvent[];
  const owner = events[0].Enter?.process;
  assert.ok(owner);
  assert.equal(owner.Coordinator.declaration.Declared.module, entry);
  const local = events.filter((event) => {
    const [detail] = Object.values(event);
    return Bun.deepEquals(detail.process ?? detail.caller, owner);
  });
  const boundary = project(inputs.program, { entry, ...action.CallExport }, guest);
  observation = { digest, boundary, scope: { global: guestScope(events, owner), root: guestScope(local, owner) } };
} else {
  assert.ok(mode === "native" || mode === "raw");
  const native = captureNative();
  const global = nativeScope(native.steps);
  const root = nativeScope(native.histories[0]);
  assert.equal(global.length, 2);
  assert.equal(root.length, 2);
  assert.ok(native.histories.slice(1).every((history) => nativeScope(history).length === 0));
  observation = mode === "raw"
    ? { digest, pin: definitions.revision, native_entry_statement: native.entry_statement,
      native_global_steps: native.steps, native_histories: native.histories }
    : { digest, boundary: native.projected, scope: { global, root } };
}

function canonicalJson(value: unknown) {
  return JSON.stringify(value, (_key, current) => {
    if (current === null || typeof current !== "object" || Array.isArray(current)) return current;
    return Object.fromEntries(Object.keys(current).sort().map((key) => [key, current[key]]));
  });
}
console.log(JSON.stringify({ end: "final", cells: { observations: [canonicalJson(observation)] }, readings: [] }));
