import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { fixtures, type Entry } from "./fixture";

const { protocol, inputs } = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
assert.ok(Object.hasOwn(fixtures, inputs.entry));
const { source, stage } = fixtures[inputs.entry as Entry];
assert.notEqual(stage, "guest");
assert.deepEqual(inputs.invocations, [{ CallExport: { name: "run", arguments: [] } }]);

const oracle = Bun.env.STARSTREAM_EFFECT_SIGNATURE_ORACLE;
const result = oracle
  ? Bun.spawnSync([oracle, source])
  : Bun.spawnSync([Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle"), "--diagnostics"], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
      source: { $hex: (await Bun.file(source).bytes()).toHex() },
      entry_path: inputs.entry,
    } })),
  });
assert.equal(result.exitCode, 0, result.stderr.toString());
const answer = JSON.parse(result.stdout.toString());
if (oracle) assert.equal(answer.stage, stage);
else assert.match(answer.refused?.reason ?? "", new RegExp(`^${stage}:entry:`));
assert.equal(typeof answer.message, "string");

const message = stage === "codegen"
  ? "effect handler unknown"
  : "starstream:effects/events::probe expects [I32] -> [] and core emits [] -> [I32, I64]";
if (stage === "codegen") assert.match(answer.message, /effect handler unknown/);
else {
  assert.match(answer.message, /starstream:effects\/events::probe/);
  assert.match(answer.message, /expected `\[I32\] -> \[\]`/);
  assert.match(answer.message, /found `\[\] -> \[I32, I64\]`/);
}
console.log(JSON.stringify({ end: "rejected", message: `${stage}: ${message}`, readings: [] }));
