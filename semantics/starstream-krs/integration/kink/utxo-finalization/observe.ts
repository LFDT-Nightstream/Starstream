import assert from "node:assert/strict";
import { join } from "node:path";
import { feedFreshUtxos } from "./feed";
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
  const feed = feedFreshUtxos(guestTrace(end).instance_events, outcome.Returned.resources, logicalReplayEncoding(), methods);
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
  suffix = attributeFinalization(
    finalization.suffix, allocations, observed.histories.length - allocations,
    finalization.statement.outputs as Output[],
    (_, index) => {
      const count = finalization.getter_records[index].find((field: { name: string }) => field.name === "count");
      assert.equal(count?.carrier, "s64");
      return { count: count.value };
    },
    (selector) => {
      const named = Object.entries(observed.method_names).find(([, words]) => Bun.deepEquals(words, selector));
      assert.ok(named);
      return named[0];
    },
  );
} else {
  throw new Error("Expected guest or native observation mode");
}

console.log(JSON.stringify({ end: "final", cells: { observations: [JSON.stringify({ digest: fixture.digest, suffix })] }, readings: [] }));
