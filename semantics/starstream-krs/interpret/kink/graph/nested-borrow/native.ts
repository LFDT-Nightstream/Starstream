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
assert.equal(action?.RunTest.module, entry);
const index = action.RunTest.index;
const test = selectors[index];
assert.ok(test);

const source = await Bun.file(sourcePath).bytes();
const sourceDigest = new Bun.CryptoHasher("sha256").update(source).digest("hex");
assert.equal((await Bun.file(artifactPath + ".sha256").text()).trim(), sourceDigest);
assert.deepEqual(inputs.program, parseExactJson(await Bun.file(artifactPath).text()));

const oracle = Bun.env.STARSTREAM_NESTED_BORROW_ORACLE ?? join(packageDirectory,
  "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-token-output-oracle");
const run = Bun.spawnSync([oracle, "--embedded-test"], { stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
  source: { $hex: source.toHex() }, entry_path: entry, test_name: test, scalar_events: true, utxo_outputs: true,
} })) });
assert.equal(run.exitCode, 0, run.stderr.toString());

type Event = { abi: string; name: string; values: number[] };
type UtxoContext = { dropped: boolean; methods: string[][] };
const result = parseExactJson(run.stdout.toString()) as { end: string; cells: {
  outcome: string; scalar_events: Event[]; utxo_outputs: UtxoContext[];
} };
assert.equal(result.end, "final");
assert.equal(result.cells.outcome, "returned");
const [output, ...others] = result.cells.utxo_outputs;
assert.deepEqual(others, []);
assert.ok(output);
const events = result.cells.scalar_events.map(({ abi, name, values }) => {
  assert.equal(abi, "trace");
  assert.equal(name, "mark");
  assert.equal(values.length, 1);
  return values[0];
});
const retired = index === 3;
if (!retired) {
  const expectedMethods = ["get", "increment", "finish"].map(method => {
    const hash = Buffer.from(new Bun.CryptoHasher("sha256").update(method).digest());
    return [0, 8, 16, 24].map(offset => hash.readBigUInt64LE(offset).toString());
  });
  assert.equal(output.dropped, false);
  assert.deepEqual(output.methods, expectedMethods);
}

const elements = events.map((value, index) => ({ index, depth: index, rule: null, side: null, value }));
const cells = {
  outcome: "completed",
  reason: "",
  observations: retired ? [JSON.stringify({ sourceDigest, nativeOutcome: result.cells.outcome, events, ...output })] : [],
};
console.log(JSON.stringify({
  end: "final",
  cells,
  ...(!retired && { observations: { schema: "krs-observations/1", channels: [
    { name: "scalar-event-values", kind: "log", elements, closed: "end", open: null },
  ] } }),
  readings: [],
}));
