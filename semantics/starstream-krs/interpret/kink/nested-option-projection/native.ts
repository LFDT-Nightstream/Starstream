import assert from "node:assert/strict";
import { join } from "node:path";
import { oraclePath, provenance } from "../disclosure-execution/provenance";
import { defect, sourceHashes, testName } from "./fixtures";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry: string; invocations: unknown[] };
};
assert.equal(protocol, "kink-implementation/6");
const entry = inputs.entry;
const test = { module: entry, index: 0 };
assert.deepEqual(inputs.invocations, [{ RunTest: test }]);
const expected = sourceHashes.get(entry);
assert.ok(expected);
const root = join(import.meta.dir, "fixtures");
const fixture = join(root, entry);
assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(fixture).bytes(), "hex"), expected);

const pinned = Bun.env.STARSTREAM_DISCLOSURE_NATIVE;
assert.ok(pinned, "Set STARSTREAM_DISCLOSURE_NATIVE to the frozen disclosure observer directory");
const runtime = await provenance(pinned);
assert.deepEqual(await Bun.file(join(pinned, "provenance.json")).json(), runtime);
const result = Bun.spawnSync([oraclePath(pinned), fixture, "test", testName]);

if (entry === defect) {
  const checker = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(checker, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen module checker");
  assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(checker).bytes(), "hex"),
    "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754");
  const checked = Bun.spawnSync([checker, fixture, root]);
  assert.equal(checked.exitCode, 0, checked.stderr.toString());
  assert.deepEqual(JSON.parse(checked.stdout.toString()).diagnostics, []);
  assert.equal(result.exitCode, 1, result.stderr.toString());
  assert.equal(result.stdout.toString(), "");
  const message = result.stderr.toString().trim();
  assert.match(message, /^Error: failed to compile program: \[/);
  console.log(JSON.stringify({ end: "rejected", message, readings: [] }));
} else {
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const { events } = JSON.parse(result.stdout.toString()) as { events: number[] };
  assert.ok(events.every(Number.isSafeInteger));
  const application_events = events.map(value => ({ Emit: {
    process: { Coordinator: { id: 0, declaration: { EmbeddedTest: test } } },
    declaration: { AbiEvent: { module: entry, abi: "Observations", name: "Value" } },
    values: [value],
  } }));
  console.log(JSON.stringify({
    end: "final", cells: { outcome: "completed", reason: "", guest: { trace: { application_events } } }, readings: [],
  }));
}
