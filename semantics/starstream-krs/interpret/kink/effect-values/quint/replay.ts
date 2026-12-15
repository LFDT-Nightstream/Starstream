import { deepStrictEqual, notDeepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { join, resolve } from "node:path";
import { centeredWord, qnt, stageExecution, type NativeStep, type RootWord } from "../../../../integration/kink/quint-replay";
import { nativeSource } from "../../../../native-revision";
import { revision, test } from "../fixtures";

const repository = resolve(Bun.env.STARSTREAM_REPO ?? join(import.meta.dir, "../../../../../.."));
const selector = "outer_handler_receives_arguments_and_returns_a_wide_scalar";
const nativeTest = nativeSource(repository, revision, test).toString();
const original = nativeTest.slice(nativeTest.indexOf("async fn " + selector)).match(/r#"([\s\S]*?)"#/)?.[1];
ok(original);
const effectDirectory = join(repository, "semantics/starstream-krs/interpret/kink/effect-values");
const source = await Bun.file(join(effectDirectory, "cases/wide-u64.star")).bytes();
strictEqual(new TextDecoder().decode(source), original);
const digest = new Bun.CryptoHasher("sha256").update(source).digest("hex");

type Capture = { source_sha256: string; execution: NativeStep[] };
function readCapture(text: string) {
  return JSON.parse(text, (_key, value, context) =>
    typeof value === "number" && !Number.isSafeInteger(value) ? BigInt(context.source) : value,
  ) as Capture;
}
type Hex = { $hex: string };
type ProjectedStep = Partial<Record<"Raise" | "Enter" | "Return" | "Resume", { effect?: Hex; root: Hex }>>;
type Phase = keyof ProjectedStep;
type Field = { "#bigint": string };
type ItfState = {
  call_stack: { kind: { tag: string }; expected_arguments: Field[]; expected_result: Field[] }[];
  curr_cid_phase: { tag: string };
};

const invocation = { source: { $hex: source.toHex() }, script: "main" };
function request(inputs: typeof invocation & { capture_execution?: true }) {
  return Buffer.from(JSON.stringify({ protocol: "kink-implementation/6", inputs }));
}
const capture = readCapture(await Bun.file(join(import.meta.dir, "saved-execution.json")).text());
strictEqual(capture.source_sha256, digest);
const native = Bun.env.STARSTREAM_WIDE_EFFECT_NATIVE_ORACLE ?? join(repository,
  "semantics/starstream-krs/integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
const fresh = Bun.spawnSync([native, "--effect-values"], {
  stdin: request({ ...invocation, capture_execution: true }), stdout: "pipe", stderr: "pipe",
});
strictEqual(fresh.exitCode, 0, fresh.stderr.toString());
deepStrictEqual(readCapture(fresh.stdout.toString()), capture);

const projected = Bun.spawnSync([process.execPath, join(effectDirectory, "observe.ts")], {
  stdin: request(invocation),
  env: { ...Bun.env, STARSTREAM_NATIVE_LEDGER_ORACLE: "/unused-native-effect-encoder" },
  stdout: "pipe", stderr: "pipe",
});
strictEqual(projected.exitCode, 0, projected.stderr.toString());
const projection = JSON.parse(projected.stdout.toString()) as { end: string; cells: { effect_steps: ProjectedStep[] } };
strictEqual(projection.end, "final");
strictEqual(projection.cells.effect_steps.length, 4);

function words(root: Hex) {
  ok(/^[0-9a-f]{64}$/.test(root.$hex));
  const bytes = Buffer.from(root.$hex, "hex");
  return [0, 8, 16, 24].map(offset => bytes.readBigUInt64LE(offset));
}

function effectHex(id?: number[]) {
  ok(id?.length === 8);
  const bytes = Buffer.alloc(32);
  id.forEach((word, index) => bytes.writeUInt32LE(word, index * 4));
  return { $hex: bytes.toString("hex") };
}

function unique(event: string) {
  const indices = capture.execution.flatMap((step, index) => step.event === event ? [index] : []);
  strictEqual(indices.length, 1);
  return indices[0];
}

function bind(phase: Phase, event: string, field: "arguments" | "result", index: number) {
  const stepIndex = unique(event);
  const step = capture.execution[stepIndex];
  const checked = projection.cells.effect_steps[index][phase];
  ok(checked);
  const krsWords = words(checked.root);
  deepStrictEqual(step[field]?.map(word => BigInt(word)), krsWords);
  if (checked.effect) deepStrictEqual(effectHex(step.effect), checked.effect);
  return { stepIndex, krsWords, step };
}

const raised = bind("Raise", "raise_effect", "arguments", 0);
const entered = bind("Enter", "enter_effect_handler", "arguments", 1);
const returned = bind("Return", "exit_effect_handler", "result", 2);
const resumed = bind("Resume", "resume_effect", "result", 3);
deepStrictEqual([entered.stepIndex, returned.stepIndex, resumed.stepIndex],
  [raised.stepIndex + 1, raised.stepIndex + 2, raised.stepIndex + 3]);
strictEqual(capture.execution[0].event, "begin_execution");
strictEqual(capture.execution.at(-1)?.event, "return");

const { evidence, run } = await stageExecution(repository, revision, "starstream-quint-wide-effect-");
const baseline = await run<ItfState>("wide-effect", [...capture.execution.map(qnt), "execution_complete"]);
strictEqual(baseline.length, capture.execution.length + 2);
const unit: RootWord[] = [0, 0, 0, 0];
const substitutions = [
  { label: "unit-handler-arguments", field: "arguments", boundary: entered, pending: "expected_arguments", state: "EffectHandlerPending" },
  { label: "unit-resumption-result", field: "result", boundary: resumed, pending: "expected_result", state: "EffectResumePending" },
] as const;

const verified = [];
for (const { label, field, boundary: { stepIndex, step, krsWords }, pending, state } of substitutions) {
  const predecessor = baseline[stepIndex];
  strictEqual(predecessor.curr_cid_phase.tag, state);
  const frame = predecessor.call_stack.at(-1);
  ok(frame);
  strictEqual(frame.kind.tag, "EffectCall");
  deepStrictEqual(frame[pending].map(word => BigInt(word["#bigint"])), krsWords.map(centeredWord));
  notDeepStrictEqual(krsWords, unit.map(word => BigInt(word)));
  const actions = [...capture.execution.slice(0, stepIndex).map(qnt), qnt({ ...step, [field]: unit }) + ".fail()"];
  const negative = await run<ItfState>(label, actions, true);
  deepStrictEqual(negative, baseline.slice(0, stepIndex + 1));
  verified.push({ step: stepIndex, event: step.event, field, phase: state, retainedStates: negative.length });
}
console.log(JSON.stringify({ source_sha256: digest, baselineStates: baseline.length, substitutions: verified, evidence }));
