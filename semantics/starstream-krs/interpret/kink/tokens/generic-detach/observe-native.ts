import { basename } from "node:path";
import { nativeOracle, source } from "./fixture";

const request = await Bun.stdin.json();
if (request.protocol !== "kink-implementation/6" || request.inputs?.entry !== basename(source)) {
  throw new Error("Expected the original generic detach entry");
}

const bytes = await Bun.file(source).bytes();
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? nativeOracle;
const result = Bun.spawnSync([oracle, "--diagnostics"], {
  stdin: Buffer.from(JSON.stringify({ protocol: request.protocol, inputs: {
    source: { $hex: Buffer.from(bytes).toString("hex") },
  } })),
  stdout: "pipe",
  stderr: "pipe",
});
if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
const { refused, ...answer } = JSON.parse(result.stdout.toString());
// The compiler end label belongs to its own definition. Keep the real phase
// and diagnostic in the snapshot payload for this interpreter corpus.
if (refused) answer.message = `${refused.reason}\n${answer.message}`;
console.log(JSON.stringify(answer));
