import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { join, resolve } from "node:path";
import { nativeSource } from "../../../../native-revision";
import { qnt, stageExecution, identity, type NativeStep } from "../../quint-replay";

const repository = resolve(Bun.env.STARSTREAM_REPO ?? join(import.meta.dir, "../../../../../.."));
const fixturePath = "semantics/starstream-krs/integration/kink/effect-scope-walk/cases";
const nativeTest = "starstream-proving-runtime/tests/effect_stack_walk.rs";
const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const selector = "traced_scope_walks_satisfy_the_quint_specification";

type Actor = { Utxo: { id: number } } | { Coordinator: {
  id: number; declaration: { Declared: { module: string; name: string } };
} };
type GuestEffect = { Abi: { abi: string; name: string } };
type GuestEvent = {
  OpenEffectScope?: { process: Actor; effects: GuestEffect[] };
  CloseEffectScope?: { process: Actor };
} & Partial<Record<"RaiseEffect" | "EnterEffect" | "ReturnEffect" | "ResumeEffect", {
  process: Actor; effect: GuestEffect;
}>>;
type GuestPoint = { rule: string; side: string; events: GuestEvent[] };
type Capture = {
  id: string; source_sha256: string; native_capture_sha256: string; guest_capture_sha256: string;
  execution: NativeStep[]; search: GuestPoint[]; events: GuestEvent[];
};
type BigIntValue = { "#bigint": string };
type Participant = { tag: "Coord" | "Utxo"; value: BigIntValue };
type ItfState = {
  curr: Participant;
  effect_head: { tag: "Some"; value: BigIntValue } | { tag: "None" };
  effect_arena: { frame_id: BigIntValue; owner: Participant; effects: { "#set": string[] }; parent: ItfState["effect_head"] }[];
  call_stack: { expected_identity: { tag: string; value: string }; kind: { tag: string } }[];
};

function hash(value: string | Uint8Array) {
  return new Bun.CryptoHasher("sha256").update(value).digest("hex");
}

const saved = await Bun.file(join(import.meta.dir, "saved-traces.json")).json() as {
  pinned_revision: string; native_selector: string; captures: Capture[];
};
strictEqual(saved.pinned_revision, revision);
strictEqual(saved.native_selector, selector);
deepStrictEqual(saved.captures.map(({ id }) => id), ["raise-from-handler", "quint-constructor"]);
const testSource = nativeSource(repository, revision, nativeTest).toString();
const original = testSource.match(/const OUTER_HANDLER: &str = r#"([\s\S]*?)"#;/)?.[1];
const variant = testSource.match(new RegExp(`fn ${selector}\\(\\) -> wasmtime::Result<\\(\\)> \\{([\\s\\S]*?)^\\}`, "m"))?.[1];
ok(original && variant);
const [from, to, compact] = variant.slice(variant.indexOf("let constructed"), variant.indexOf("for source")).matchAll(/"((?:[^"\\]|\\.)*)"/g)
  .map(match => JSON.parse(match[0]) as string).toArray();
ok(from && to && compact && original.split(from).length === 2);
const expectedSources = [original, original.replace(from, to) + compact];

const { evidence, run } = await stageExecution(repository, revision, "starstream-quint-effect-scope-");

function actor(process: Actor | Participant) {
  if ("tag" in process) {
    if (process.tag === "Coord") {
      strictEqual(process.value["#bigint"], "1");
      return "entry";
    }
    strictEqual(process.tag, "Utxo");
    return `utxo-${process.value["#bigint"]}`;
  }
  if ("Coordinator" in process) {
    strictEqual(process.Coordinator.id, 0);
    strictEqual(process.Coordinator.declaration.Declared.name, "main");
    return "entry";
  }
  return `utxo-${process.Utxo.id}`;
}

function guestEffect({ Abi: { abi, name } }: GuestEffect) {
  strictEqual(abi, "effects");
  return name;
}

// Native hashes the canonical effect spelling, then renders each little-endian
// u64 as hex. Only these three declared effect names occur in the two sources.
const effectNames = new Map(["nested", "ping", "other"].map(name => {
  const digest = Buffer.from(hash("effects#" + name), "hex");
  const key = [0, 8, 16, 24].map(offset => digest.readBigUInt64LE(offset).toString(16).padStart(16, "0")).join("");
  return [key, name];
}));
function nativeEffect(identity: string) {
  const name = effectNames.get(identity);
  ok(name, `Unknown native effect ${identity}`);
  return name;
}

function head(state: ItfState) {
  strictEqual(state.effect_head.tag, "Some");
  const index = Number(state.effect_head.value["#bigint"]);
  ok(Number.isSafeInteger(index) && index >= 0);
  const frame = state.effect_arena[index];
  ok(frame);
  return frame;
}

const phases = {
  RaiseEffect: "raise", EnterEffect: "enter", ReturnEffect: "return", ResumeEffect: "resume",
} as const;
function guestRoutes(events: GuestEvent[]) {
  return events.flatMap(event => Object.entries(phases).flatMap(([key, phase]) => {
    const step = event[key as keyof typeof phases];
    return step ? [{ phase, owner: actor(step.process), effect: guestEffect(step.effect) }] : [];
  }));
}

function scope(frame: ReturnType<typeof head>) {
  return { owner: actor(frame.owner), effects: frame.effects["#set"].map(nativeEffect) };
}

function guestScope(open: NonNullable<GuestEvent["OpenEffectScope"]>) {
  return { owner: actor(open.process), effects: open.effects.map(guestEffect) };
}

function compare(capture: Capture, states: ItfState[]) {
  strictEqual(states.length, capture.execution.length + 2);
  const skipIndices = capture.execution.flatMap(({ event }, index) => event === "skip_effect_handler" ? [index] : []);
  strictEqual(skipIndices.length, 1);
  const [skip] = skipIndices;
  const skipped = head(states[skip]);
  deepStrictEqual(states[skip + 1].effect_head, skipped.parent);
  deepStrictEqual(states[skip].curr, states[skip + 1].curr);
  const registers = capture.execution.flatMap(({ event }, index) =>
    event === "add_effect_handler" ? [scope(head(states[index + 1]))] : []);
  const opens = capture.events.flatMap(({ OpenEffectScope }) => OpenEffectScope ? [guestScope(OpenEffectScope)] : []);
  deepStrictEqual(registers, opens);
  strictEqual(opens.length, 3);

  const [before, after, first, nested] = capture.search;
  strictEqual(capture.search.length, 4);
  deepStrictEqual(capture.search.map(({ rule, side }) => [rule, side]), [
    ["crate::runtime::effect::keep_searching", "before"], ["crate::runtime::effect::keep_searching", "after"],
    ["crate::runtime::effect::call_effect_handler", "after"], ["crate::runtime::effect::call_effect_handler", "after"],
  ]);
  deepStrictEqual(before.events, after.events);
  deepStrictEqual(before.events, capture.events.slice(0, before.events.length));
  const guestFrames: ReturnType<typeof guestScope>[] = [];
  for (const { OpenEffectScope, CloseEffectScope } of before.events) {
    if (OpenEffectScope) guestFrames.push(guestScope(OpenEffectScope));
    if (CloseEffectScope) strictEqual(guestFrames.pop()?.owner, actor(CloseEffectScope.process));
  }
  deepStrictEqual(guestFrames.at(-1), scope(skipped));
  strictEqual(guestRoutes(before.events).at(-1)?.phase, "raise");
  for (const point of [first, nested]) {
    deepStrictEqual(point.events, capture.events.slice(0, point.events.length));
    strictEqual(guestRoutes(point.events).at(-1)?.phase, "enter");
  }

  const routes = capture.execution.flatMap((step, index) => {
    const before = states[index];
    const after = states[index + 1];
    switch (step.event) {
      case "raise_effect": return [{ phase: "raise", owner: actor(before.curr), effect: nativeEffect(identity(step.effect)) }];
      case "enter_effect_handler":
        return [{ phase: "enter", owner: actor(after.curr), effect: nativeEffect(identity(step.effect)) }];
      case "exit_effect_handler": case "resume_effect": {
        const pending = before.call_stack.at(-1);
        strictEqual(pending?.kind.tag, "EffectCall");
        ok(pending);
        strictEqual(pending.expected_identity.tag, "Some");
        const effect = nativeEffect(pending.expected_identity.value);
        return step.event === "exit_effect_handler"
          ? [{ phase: "return", owner: actor(before.curr), effect }]
          : [{ phase: "resume", owner: actor(after.curr), effect }];
      }
      default: return [];
    }
  });
  deepStrictEqual(routes, guestRoutes(capture.events));
  strictEqual(routes.length, 8);
  return { skipped: { frame: Number(skipped.frame_id["#bigint"]), ...scope(skipped) }, routes };
}

for (const [index, capture] of saved.captures.entries()) {
  const source = await Bun.file(join(repository, fixturePath, capture.id + ".star")).text();
  strictEqual(source, expectedSources[index]);
  strictEqual(hash(source), capture.source_sha256);
  for (const digest of [capture.native_capture_sha256, capture.guest_capture_sha256]) {
    ok(/^[a-f0-9]{64}$/.test(digest));
  }
  const liveGuest = Bun.argv.includes("--live-guest");
  if (liveGuest) {
    const result = Bun.spawnSync([process.execPath, join(import.meta.dir, "../observe-krs.ts"), "--capture"], {
      cwd: repository,
      stdin: Buffer.from(JSON.stringify({ protocol: "kink-implementation/6", inputs: {
        source: { $hex: Buffer.from(source).toString("hex") }, script: "main",
      } })),
      stdout: "pipe", stderr: "pipe",
    });
    strictEqual(result.exitCode, 0, result.stderr.toString());
    const { search, events } = JSON.parse(result.stdout.toString()) as Pick<Capture, "search" | "events">;
    capture.search = search;
    capture.events = events;
    await Bun.write(join(evidence, capture.id + ".live-guest.json"), result.stdout);
  }
  strictEqual(capture.execution[0]?.event, "begin_execution");
  strictEqual(capture.execution.at(-1)?.event, "return");
  const states = await run<ItfState>(capture.id, [...capture.execution.map(qnt), "execution_complete"]);
  const observed = compare(capture, states);
  const skip = capture.execution.findIndex(({ event }) => event === "skip_effect_handler");
  let omittedSkip;
  if (capture.id === "raise-from-handler") {
    ok(skip > 0);
    const next = capture.execution[skip + 1];
    strictEqual(next.event, "enter_effect_handler");
    await run<ItfState>(capture.id + "-omitted-skip",
      [...capture.execution.slice(0, skip).map(qnt), `${qnt(next)}.fail()`], true);
    omittedSkip = { step: skip, rejected: next.event };
  }
  console.log(JSON.stringify({ id: capture.id, states: states.length, ...observed, omittedSkip, liveGuest, evidence }));
}
