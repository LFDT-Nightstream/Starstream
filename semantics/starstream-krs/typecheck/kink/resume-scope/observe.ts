import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";

const request = await Bun.stdin.json() as { protocol: string; inputs?: { pgm?: { $text?: string } } };
const source = request.inputs?.pgm?.$text;
if (request.protocol !== "kink-implementation/6" || source === undefined) {
  throw new Error("Expected Starstream source in a KINK implementation request");
}

const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const result = Bun.spawnSync([oracle, "--diagnostics"], {
  stdin: Buffer.from(JSON.stringify({
    protocol: request.protocol,
    inputs: { source: { $hex: Buffer.from(source).toString("hex") } },
  })),
  stdout: "pipe",
  stderr: "pipe",
});
if (result.exitCode !== 0) throw new Error(result.stderr.toString());
const { end, message } = JSON.parse(result.stdout.toString()) as { end: string; message: string };
if (end !== "rejected") throw new Error(`Expected a native diagnostic, received ${end}`);
console.log(JSON.stringify({ end, message, readings: [] }));
