import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { exactInteger } from "../matrix-source";
import { pinnedCases } from "./fixture";

const request = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { entry: string; invocations: { CallExport: { name: string; arguments: unknown[] } }[] };
};
const target = request.inputs.invocations[0]?.CallExport;
if (request.protocol !== "kink-implementation/6" || request.inputs.invocations.length !== 1 || !target) {
  throw new Error("Expected one pinned checked integer call");
}
const args = target.arguments.map(exactInteger);
const fixture = (await pinnedCases()).find(({ entry, call }) => entry === request.inputs.entry &&
  call.export.replaceAll("-", "_") === target.name && call.arguments.length === args.length &&
  call.arguments.every((value, index) => value === args[index]));
if (!fixture) throw new Error("Call is absent from the original pinned overflow tests");

const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
  join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
const captured = Bun.spawnSync([oracle, "--checked-integer"], {
  stdin: Buffer.from(JSON.stringify({
    protocol: request.protocol,
    inputs: {
      width: fixture.width,
      source: { $hex: Buffer.from(fixture.source).toString("hex") },
      target: { name: fixture.call.export, arguments: args.map(String) },
    },
  })),
  stdout: "pipe",
  stderr: "pipe",
});
if (captured.exitCode !== 0) throw new Error(captured.stderr.toString());
await Bun.write(Bun.stdout, captured.stdout);
