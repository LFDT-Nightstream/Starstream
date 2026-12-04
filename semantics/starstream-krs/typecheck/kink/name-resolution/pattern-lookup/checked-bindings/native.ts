import assert from "node:assert/strict";
import { join } from "node:path";

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: { pgm: { $text: string } } };
assert.equal(protocol, "kink-implementation/6");
assert.equal(typeof inputs.pgm.$text, "string");

const parent = join(import.meta.dir, "..");
const snapshots = join(parent, "snapshots/native-helper-pattern-diagnostic");
const source = Buffer.from(inputs.pgm.$text);
const candidates = new Bun.Glob("*.json");
const matching = [];
for await (const snapshot of candidates.scan(snapshots)) {
  const entry = snapshot.replace(/\.json$/, ".star");
  if (source.equals(Buffer.from(await Bun.file(join(parent, "fixtures", entry)).bytes()))) {
    matching.push({ entry, snapshot });
  }
}
assert.equal(matching.length, 1, "Expected the exact bytes of a single existing collision fixture");
const [{ entry, snapshot }] = matching;
const reference = Bun.spawnSync(["bun", join(parent, "observe.ts"), "native"], {
  stdin: Buffer.from(JSON.stringify({ protocol, inputs: { entry_path: entry, source: { $hex: source.toString("hex") } } })),
});
assert.equal(reference.exitCode, 0, reference.stderr.toString());
const observed = JSON.parse(reference.stdout.toString()) as { end: string; cells: { diagnostic: string } };
const recorded = await Bun.file(join(snapshots, snapshot)).json() as typeof observed;
assert.equal(observed.end, recorded.end);
assert.deepEqual(observed.cells, recorded.cells);
assert.match(observed.cells.diagnostic, /^E\d{4}$/);
console.log(JSON.stringify({ end: "rejected", message: observed.cells.diagnostic, readings: [] }));
