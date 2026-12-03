import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { entry, exactInteger, pinnedSource, variants } from "./fixture";

const request = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { entry: string; invocations: { CallExport: { name: string; arguments: unknown[] } }[] };
};
const target = request.inputs.invocations[0]?.CallExport;
if (request.protocol !== "kink-implementation/6" || request.inputs.entry !== entry ||
    request.inputs.invocations.length !== 1 || !target) throw new Error("Unexpected checked u64 request");
const args = target.arguments.map(exactInteger);
if (!variants.some(({ name, arguments: original }) =>
    name === target.name && original.length === args.length && original.every((value, index) => value === args[index]))) {
  throw new Error("Call is absent from the pinned u64 cohort");
}

const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
  join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
const captured = Bun.spawnSync([oracle, "--checked-u64"], {
  stdin: Buffer.from(JSON.stringify({
    protocol: request.protocol,
    inputs: {
      source: { $hex: Buffer.from(pinnedSource()).toString("hex") },
      target: { name: target.name, arguments: args.map(String) },
    },
  })),
  stdout: "pipe",
  stderr: "pipe",
});
if (captured.exitCode !== 0) throw new Error(captured.stderr.toString());
await Bun.write(Bun.stdout, captured.stdout);
