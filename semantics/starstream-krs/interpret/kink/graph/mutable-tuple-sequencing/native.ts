import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { artifactPath, entry, selectors, sourcePath } from "./fixture";

const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { program: unknown; entry: string; invocations: { RunTest: { module: string; index: number } }[] };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry, entry);
const [action, ...rest] = inputs.invocations;
assert.deepEqual(rest, []);
assert.equal(action.RunTest.module, entry);
const test = selectors[action.RunTest.index];
assert.ok(test);

const source = await Bun.file(sourcePath).bytes();
const digest = new Bun.CryptoHasher("sha256").update(source).digest("hex");
assert.equal((await Bun.file(artifactPath + ".sha256").text()).trim(), digest);
assert.deepEqual(inputs.program, parseExactJson(await Bun.file(artifactPath).text()));
const oracle = Bun.env.STARSTREAM_TUPLE_SEQUENCING_NATIVE_ORACLE ?? join(packageDirectory,
  "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-token-output-oracle");
const run = Bun.spawnSync([oracle, "--embedded-test"], { stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
  source: { $hex: source.toHex() }, entry_path: entry, test_name: test, scalar_events: true,
} })) });
assert.equal(run.exitCode, 0, run.stderr.toString());

type Event = { abi: string; name: string; values: unknown[] };
const result = parseExactJson(run.stdout.toString()) as { end: string; cells: { outcome: string; scalar_events: Event[] } };
assert.equal(result.end, "final");
assert.equal(result.cells.outcome, "returned");
const elements = result.cells.scalar_events.map(({ abi, name, values }, index) => {
  assert.equal(abi, "trace");
  assert.equal(name, "mark");
  assert.equal(values.length, 1);
  return { index, depth: index, rule: null, side: null, value: values[0] };
});
console.log(JSON.stringify({
  end: "final",
  cells: { outcome: "completed", reason: "" },
  observations: { schema: "krs-observations/1", channels: [
    { name: "scalar-event-values", kind: "log", elements, closed: "end", open: null },
  ] },
  readings: [],
}));
