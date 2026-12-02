import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { exactInteger, pinnedMatrixSource } from "../matrix-source";
import { variants, widthForEntry } from "./fixture";

const request = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { entry: string; invocations: { CallExport: { name: string; arguments: unknown[] } }[] };
};
const target = request.inputs.invocations[0]?.CallExport;
const width = widthForEntry(request.inputs.entry);
if (request.protocol !== "kink-implementation/6" || !width ||
    request.inputs.invocations.length !== 1 || !target) throw new Error("Unexpected checked division request");
const args = target.arguments.map(exactInteger);
if (!variants(width).some(({ name, arguments: original }) =>
    name === target.name && original.length === args.length && original.every((value, index) => value === args[index]))) {
  throw new Error(`Call is absent from the pinned checked ${width} division cohort`);
}
const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
  join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
const captured = Bun.spawnSync([oracle, "--checked-integer"], {
  stdin: Buffer.from(JSON.stringify({
    protocol: request.protocol,
    inputs: {
      width,
      source: { $hex: Buffer.from(pinnedMatrixSource(width)).toString("hex") },
      target: { name: target.name, arguments: args.map(String) },
    },
  })),
  stdout: "pipe",
  stderr: "pipe",
});
if (captured.exitCode !== 0) throw new Error(captured.stderr.toString());
await Bun.write(Bun.stdout, captured.stdout);
