import assert from "node:assert/strict";
import { join } from "node:path";
import { action, fixtures, native, popped, source, workspace } from "./fixture";

const { parseExactJson } = await import(join(workspace, "krs-run.ts"));
const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { program: unknown; entry: string; invocations: [typeof action] };
};
assert.equal(protocol, "kink-implementation/6");
const fixture = fixtures.find(({ entry }) => entry === inputs.entry);
assert.ok(fixture, "Expected an original effect fixture");
const { entry, digest, artifact } = fixture;
assert.deepEqual(inputs.invocations, [action]);
const generated = join(import.meta.dir, "generated");
assert.equal((await Bun.file(join(generated, `${artifact}.sha256`)).text()).trim(), digest);
assert.deepEqual(inputs.program, parseExactJson(await Bun.file(join(generated, artifact)).text()));

type Effect = { Abi: { abi: string; name: string } };
type GuestEvent = {
  process: unknown;
  target?: unknown;
  arguments?: unknown[];
  effect?: Effect;
  effects?: Effect[];
  ty?: string;
  value?: string;
};
type NativeStep = {
  event: string;
  effect?: number[];
  arguments?: number[];
  result?: number[];
  frame_id?: number;
  handled?: boolean;
};
const effectName = ({ Abi: { abi, name } }: Effect) => abi + "#" + name;
const nativeName = "foo#hello";
const unit = [0, 0, 0, 0];

function guestObservations(events: Record<string, GuestEvent>[]) {
  const target = { Declared: { module: entry, kind: "Coordinator", name: "main" } };
  const process = { Coordinator: { id: 0, declaration: target } };
  return events.map((event) => {
    const [[kind, item], ...extra] = Object.entries(event);
    assert.deepEqual(extra, []);
    assert.deepEqual(item.process, process);
    switch (kind) {
      case "Enter":
        assert.deepEqual(item.target, target);
        assert.deepEqual(item.arguments, []);
        return { kind: "entry", instance: 0, arguments: [] };
      case "OpenEffectScope": {
        assert.equal(item.effects?.length, 1);
        return { kind: "open", instance: 0, effect: effectName(item.effects![0]) };
      }
      case "RaiseEffect":
      case "EnterEffect":
        assert.ok(item.effect);
        assert.deepEqual(item.arguments, []);
        return { kind: kind === "RaiseEffect" ? "raise" : "enter-handler", instance: 0, effect: effectName(item.effect), arguments: [] };
      case "ReturnEffect":
      case "ResumeEffect":
        assert.ok(item.effect);
        assert.equal(effectName(item.effect), nativeName);
        assert.deepEqual({ ty: item.ty, value: item.value }, { ty: "Unit", value: "Unit" });
        return { kind: kind === "ReturnEffect" ? "return-handler" : "resume-raiser", instance: 0, result: item.value };
      case "CloseEffectScope": return { kind: "close", instance: 0 };
      case "Return":
        assert.deepEqual({ ty: item.ty, value: item.value }, { ty: "Unit", value: "Unit" });
        return { kind: "return", instance: 0, result: item.value };
      default: throw new Error("Unexpected guest event " + kind);
    }
  });
}

function referencedEffect(words: number[] | undefined) {
  assert.equal(words?.length, 8);
  const bits = Buffer.alloc(32);
  for (const [index, word] of words!.entries()) bits.writeUInt32LE(word, index * 4);
  assert.equal(bits.toString("hex"), new Bun.CryptoHasher("sha256").update(nativeName).digest("hex"));
  return nativeName;
}

function nativeObservations(steps: NativeStep[]) {
  return steps.flatMap((step, index) => {
    const instance = 0;
    switch (step.event) {
      case "enter_call":
        assert.deepEqual(step.arguments, unit);
        return [{ kind: "entry", instance, arguments: [] }];
      case "push_effect_handler_frame":
        assert.equal(steps[index + 1]?.event, "add_effect_handler");
        return [];
      case "add_effect_handler":
        assert.equal(steps[index - 1]?.event, "push_effect_handler_frame");
        return [{ kind: "open", instance, effect: referencedEffect(step.effect) }];
      case "raise_effect":
      case "enter_effect_handler":
        assert.deepEqual(step.arguments, unit);
        return [{ kind: step.event === "raise_effect" ? "raise" : "enter-handler", instance, effect: referencedEffect(step.effect), arguments: [] }];
      case "exit_effect_handler":
        assert.equal(step.handled, true);
        assert.deepEqual(step.result, unit);
        return [{ kind: "return-handler", instance, result: "Unit" }];
      case "resume_effect":
        assert.deepEqual(step.result, unit);
        return [{ kind: "resume-raiser", instance, result: "Unit" }];
      case "pop_effect_handler_frame": return [{ kind: "close", instance }];
      case "return":
        assert.deepEqual(step.result, unit);
        return [{ kind: "return", instance, result: "Unit" }];
      default: throw new Error("Unexpected native event " + step.event);
    }
  });
}

async function observe() {
  const mode = Bun.argv[2];
  if (mode === "guest") {
    const { interpretProgram } = await import(join(workspace, "interpret/run.ts"));
    const end = interpretProgram(inputs.program, inputs.invocations, entry);
    assert.equal(end.class, "finished");
    assert.deepEqual(end.cells.guest.effect_scopes, []);
    if (fixture === popped) {
      assert.equal(end.cells.outcome, "trap");
      assert.deepEqual(end.cells.guest_outcome, { Trapped: { kind: "unhandled-effect" } });
      return { trap: end.cells.guest_outcome.Trapped.kind };
    }
    assert.equal(end.cells.outcome, "completed");
    assert.deepEqual(end.cells.guest_outcome, { Returned: { resources: {}, ty: "Unit", value: "Unit" } });
    return { trace: guestObservations(end.cells.guest.trace.instance_events) };
  }

  assert.equal(mode, "native");
  assert.ok(fixture);
  const result = Bun.spawnSync([native], { stdin: Buffer.from(source(fixture)), stdout: "pipe", stderr: "pipe" });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const capture = parseExactJson(result.stdout.toString()) as { source_sha256: string } & (
    { trap: string } | { histories: NativeStep[][]; execution: NativeStep[] }
  );
  assert.equal(capture.source_sha256, digest);
  if (fixture === popped) {
    assert.ok("trap" in capture);
    assert.equal(capture.trap, "unhandled-effect");
    return { trap: capture.trap };
  }
  assert.ok("histories" in capture);
  assert.equal(capture.histories.length, 1);
  assert.equal(capture.execution[0]?.event, "begin_execution");
  assert.deepEqual(capture.execution.slice(1), capture.histories[0]);
  return { trace: nativeObservations(capture.histories[0]) };
}

console.log(JSON.stringify({
  end: "final",
  cells: { observations: [JSON.stringify({ digest, ...await observe() })] },
  readings: [],
}));
