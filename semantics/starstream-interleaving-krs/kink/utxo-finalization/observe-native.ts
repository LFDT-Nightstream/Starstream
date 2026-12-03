import assert from "node:assert/strict";
import { join } from "node:path";
import { variants } from "./inputs";
import { exampleEvidence, fixture, handoff, language, nativeScheduler, replayEvidence } from "./workspace";

const [
  { parseExactJson },
  { parseInterleaverJson, runInterleaver },
  { nativeFacts },
  { attributeFinalization },
] = await Promise.all([
  import(join(language, "krs-run.ts")),
  import(join(handoff, "interleave.ts")),
  import(join(exampleEvidence, "project.ts")),
  import(join(replayEvidence, "suffix.ts")),
]);

const request = parseExactJson(await Bun.stdin.text()) as { protocol: string; inputs: { start: unknown } };
assert.equal(request.protocol, "kink-implementation/6");
const capture = await Bun.file(join(import.meta.dir, "generated", "guest.json")).json();
const agreed = Object.entries(variants(capture)).find(([, data]) => Bun.deepEquals(data.start, request.inputs.start));
assert.ok(agreed, "Expected a generated input from the pinned MULTI_UTXO capture");
const [name, selection] = agreed;

let result;
if ("nativeReason" in selection) {
  assert.throws(
    () => runInterleaver(nativeScheduler, selection.projection, false),
    (error: unknown) => error instanceof Error && error.message === "Error: " + selection.nativeReason,
  );
  result = "Disabled";
} else {
  assert.equal(name, "consumed-gap");
  const nativeFixture = Bun.env.STARSTREAM_MULTI_UTXO_ORACLE
    ?? join(fixture.ledgerOracle, "target", "debug", fixture.nativeName);
  const observed = Bun.spawnSync([nativeFixture], {
    stdin: Buffer.from(fixture.source()), stdout: "pipe", stderr: "pipe",
  });
  assert.equal(observed.exitCode, 0, observed.stderr.toString());
  const native = parseInterleaverJson(observed.stdout.toString());
  assert.equal(native.source_sha256, fixture.digest);
  const { shared, finalization } = nativeFacts(native);
  const allocations = shared.allocation.length;
  const attributed = attributeFinalization(
    finalization.suffix, allocations, native.histories.length - allocations,
    finalization.statement.outputs,
    (_: unknown, index: number) => {
      const count = finalization.getter_records[index].find((field: { name: string }) => field.name === "count");
      assert.equal(count?.carrier, "s64");
      return { count: count.value };
    },
    (selector: readonly number[]) => {
      const item = Object.entries(native.method_names).find(([, words]) => Bun.deepEquals(words, selector));
      assert.ok(item);
      return item[0];
    },
  );
  type ScanStep =
    | { operation: "get_storage"; slot: number; storage: { count: number } }
    | { operation: "read_abi"; slot: number; method: string }
    | { operation: "skip_consumed"; slot: number }
    | { operation: "finalize_coordinator" | "finish_transaction" };
  const observations = (attributed as ScanStep[]).flatMap((step): unknown[] => {
    switch (step.operation) {
      case "get_storage": return [{ GetStorage: { slot: step.slot, storage: step.storage } }];
      case "read_abi": return [{ ReadAbi: { slot: step.slot, method: step.method } }];
      case "skip_consumed": return [{ SkipConsumed: { slot: step.slot } }];
      default: return [];
    }
  });
  const output_cursor = observations.reduce<number>(
    (seen, step) => (step as { ReadAbi?: unknown }).ReadAbi ? seen : seen + 1, 0,
  );
  assert.equal(output_cursor, allocations);
  result = { Advanced: { output_cursor, observations } };
}

console.log(JSON.stringify({ end: "final", cells: { result }, readings: [] }));
