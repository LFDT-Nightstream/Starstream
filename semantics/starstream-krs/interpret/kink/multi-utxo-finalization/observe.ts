import assert from "node:assert/strict";
import { join } from "node:path";
import { action, digest, entry, nativeExecutable, packageDirectory, pin, source } from "./fixture";
import { type GuestCapture, type NativeCapture, guestFacts, nativeFacts } from "./project";

const { parseExactJson } = await import(join(packageDirectory, "krs-run.ts"));
const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { entry: string; invocations: [typeof action]; program: unknown };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry, entry);
assert.deepEqual(inputs.invocations, [action]);
assert.ok(inputs.program);
assert.equal((await Bun.file(join(import.meta.dir, "generated/source-sha256")).text()).trim(), digest);
const compiledArtifact = parseExactJson(await Bun.file(join(import.meta.dir, "generated/checked.json")).text());
assert.deepEqual(inputs.program, compiledArtifact, "case must use the checked artifact from the pinned source");

const mode = Bun.argv[2];
let observation: unknown;
if (mode === "guest") {
  const { interpretProgram } = await import(join(packageDirectory, "interpret/run.ts"));
  const result = interpretProgram(inputs.program, inputs.invocations, entry) as GuestCapture;
  observation = { digest, ...guestFacts(result) };
} else {
  assert.ok(mode === "native" || mode === "raw");
  const result = Bun.spawnSync([nativeExecutable], { stdin: Buffer.from(source()), stdout: "pipe", stderr: "pipe" });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const capture = parseExactJson(result.stdout.toString()) as NativeCapture;
  assert.equal(capture.source_sha256, digest);
  const { shared, finalization } = nativeFacts(capture);
  observation = mode === "native" ? { digest, ...shared } : { digest, pin, ...finalization };
}

console.log(JSON.stringify({ end: "final", cells: { observations: [JSON.stringify(observation)] }, readings: [] }));
