import assert from "node:assert/strict";
import { join } from "node:path";
import { feedFreshUtxos } from "./feed";
import { instanceHistories } from "./process-histories";
import { type Output, attributeFinalization } from "./suffix";
import { fixture, integration, packageDirectory, runtimeEvidence } from "./workspace";

const [{ parseExactJson }, { parseInterleaverJson, runInterleaver, methods }] = await Promise.all([
  import(join(packageDirectory, "krs-run.ts")),
  import(join(integration, "interleave.ts")),
]);
const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { entry: string; invocations: [typeof fixture.action]; program: unknown };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry, fixture.entry);
assert.deepEqual(inputs.invocations, [fixture.action]);
const generated = join(import.meta.dir, "generated");
assert.equal((await Bun.file(join(generated, "source-sha256")).text()).trim(), fixture.digest);
assert.deepEqual(
  inputs.program, parseExactJson(await Bun.file(join(generated, "checked.json")).text()),
  "Expected the checked artifact for the pinned fixture",
);

const mode = Bun.argv[2];
let suffix;
let histories;
if (mode === "guest") {
  const [
    { interpretProgram },
    { guestOutcome, guestTrace, logicalReplayEncoding },
  ] = await Promise.all([
    import(join(packageDirectory, "interpret/run.ts")),
    import(join(integration, "guest-transaction.ts")),
  ]);
  const end = interpretProgram(inputs.program, inputs.invocations, fixture.entry);
  assert.equal(end.class, "finished");
  assert.equal(end.cells.outcome, "completed");
  const outcome = guestOutcome(end);
  assert.ok("Returned" in outcome);
  const { instance_events } = guestTrace(end);
  const feed = feedFreshUtxos(instance_events, outcome.Returned.resources, logicalReplayEncoding(), methods);
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const replay = runInterleaver(oracle, feed.projection, false);
  assert.equal(replay.replay, undefined);
  assert.deepEqual(replay.coordinators, [0]);
  assert.deepEqual(replay.utxos, feed.projection.instances.slice(1).map((_, index) => index + 1));
  assert.deepEqual(replay.tokens, []);
  const rootReturn = replay.steps.findLastIndex((step: { event: string }) => step.event === "return");
  assert.ok(rootReturn >= 0);
  suffix = attributeFinalization(
    replay.steps.slice(rootReturn + 1), replay.utxos.length, replay.coordinators.length,
    replay.statement.outputs as Output[], feed.storage, feed.method,
  );
  const initial = instance_events.flatMap(event => {
    if (!("Create" in event)) return [];
    assert.equal(event.Create.arguments.length, 1);
    return [event.Create.arguments[0]];
  });
  histories = instanceHistories(feed.projection.instances, replay.statement.outputs, initial, feed.method);
} else if (mode === "native") {
  const { nativeFacts } = await import(join(runtimeEvidence, "project.ts"));
  const result = Bun.spawnSync([fixture.nativeExecutable], {
    stdin: Buffer.from(fixture.source()), stdout: "pipe", stderr: "pipe",
  });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const observed = parseInterleaverJson(result.stdout.toString());
  assert.equal(observed.source_sha256, fixture.digest);
  const { shared, finalization } = nativeFacts(observed);
  const allocations = shared.allocation.length;
  const nativeMethod = (selector: readonly number[]) => {
    const named = Object.entries(observed.method_names).find(([, words]) => Bun.deepEquals(words, selector));
    assert.ok(named);
    return named[0];
  };
  suffix = attributeFinalization(
    finalization.suffix, allocations, observed.histories.length - allocations,
    finalization.statement.outputs as Output[],
    (_, index) => {
      const count = finalization.getter_records[index].find((field: { name: string }) => field.name === "count");
      assert.equal(count?.carrier, "s64");
      return { count: count.value };
    },
    nativeMethod,
  );
  histories = instanceHistories(observed.histories, finalization.statement.outputs as Output[],
    shared.allocation.map(({ initial }) => initial), nativeMethod);
} else {
  throw new Error("Expected guest or native observation mode");
}

console.log(JSON.stringify({ end: "final", cells: { observations: [JSON.stringify({ digest: fixture.digest, suffix, histories })] }, readings: [] }));
