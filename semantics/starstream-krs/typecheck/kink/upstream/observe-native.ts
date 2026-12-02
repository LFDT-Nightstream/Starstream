import { resolve } from "node:path";

const mode = Bun.argv[2];
if (mode !== "--check-acceptance" && mode !== "--typecheck-snapshot") {
  throw new Error("Expected a native checker observation mode");
}
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { source?: string; pgm?: { $text?: string } };
};
const source = mode === "--typecheck-snapshot" ? inputs.source : inputs.pgm?.$text;
if (protocol !== "kink-implementation/6" || typeof source !== "string") {
  throw new Error("Expected the original single-file checker source");
}
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ??
  resolve(import.meta.dir, "../../../target/debug/starstream-native-oracle");
const result = Bun.spawnSync([oracle, mode], {
  stdin: Buffer.from(JSON.stringify({ protocol, inputs: { pgm: { $text: source } } })),
  stdout: "pipe", stderr: "pipe",
});
if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
process.stdout.write(result.stdout);
