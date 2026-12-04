import assert from "node:assert/strict";
import { join } from "node:path";
import { canonicalJSON } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { entry } from "../fixture";
import { nativePaths, pin, provenance, repository, scoreSource } from "./provenance";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string; test_name: string };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, entry);
const scenario = inputs.test_name;
assert.ok(scenario === "example" || scenario === "load-active" || scenario === "load-terminal");
const source = Buffer.from(inputs.source.$hex, "hex");
const pinned = Bun.spawnSync(["git", "-C", repository, "show", `${pin}:${scoreSource}`]);
assert.equal(pinned.exitCode, 0, pinned.stderr.toString());
assert.deepEqual(source, pinned.stdout, "Expected the exact pinned Score source");

function run(command: string[], stdin: Buffer): unknown {
  const child = Bun.spawnSync(command, { stdin, stdout: "pipe", stderr: "pipe" });
  assert.equal(child.exitCode, 0, child.stderr.toString());
  return JSON.parse(child.stdout.toString());
}

function observeExample(answer: unknown) {
  const { fields, output_count, dropped, events, methods } = answer as {
    fields: { name: string; type: string; value: string }[];
    output_count: number;
    dropped: boolean;
    events: unknown[];
    methods: string[][];
  };
  assert.deepEqual(fields.map(({ name, type }) => [name, type]), [
    ["yield", "s32"], ["chips", "s64"], ["mult", "s64"], ["yield1", "s32"], ["yield1-v1", "s32"],
  ]);
  assert.equal(fields[3].value, "1");
  assert.equal(fields[4].value, "2");
  return {
    outcome: "returned",
    output: {
      count: output_count, live: !dropped, suspension: Number(fields[0].value),
      storage: {
        chips: BigInt.asUintN(64, BigInt(fields[1].value)).toString(),
        mult: BigInt.asUintN(64, BigInt(fields[2].value)).toString(),
      },
      methods,
    },
    events: events.length,
  };
}

async function native() {
  const directory = Bun.env.STARSTREAM_COMPLETION_SCORE_ORACLES;
  assert.ok(directory, "Set STARSTREAM_COMPLETION_SCORE_ORACLES to the attested observer directory");
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), await provenance(directory));
  const oracles = nativePaths(directory);
  if (scenario === "example") return observeExample(run([oracles.main], source));
  if (scenario === "load-terminal") return run([oracles.terminal], source);
  const {
    constructor: { events, ...constructor }, ...history
  } = run([oracles.main, "--load-active"], source) as { constructor: { events: unknown[] } };
  assert.deepEqual(events, []);
  return { constructor, ...history };
}

function checked() {
  const path = scenario === "example" ? "../observe.ts" : `../${scenario}/observe.ts`;
  const answer = run([process.execPath, join(import.meta.dir, path)],
    Buffer.from(JSON.stringify({ protocol, inputs }))) as { end: string; cells: { diagnostic: string } };
  assert.equal(answer.end, "final");
  return JSON.parse(answer.cells.diagnostic);
}

const observed = Bun.argv[2] === "--native" ? await native() : checked();
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(observed) }, readings: [] }));
