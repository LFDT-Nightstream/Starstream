import { join } from "node:path";
import { isDeepStrictEqual } from "node:util";
import { packageDirectory } from "../../../../../krs-run";
import { actions, entry, pinnedFixture } from "./fixture";

const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry: string; invocations: { CallExport: { name: string; arguments: unknown[] } }[] };
};
const target = request.inputs.invocations[0]?.CallExport;
if (request.protocol !== "kink-implementation/6" || request.inputs.entry !== entry ||
    request.inputs.invocations.length !== 1 || !target ||
    !actions.some(({ name, arguments: values }) => name === target.name && isDeepStrictEqual(values, target.arguments))) {
  throw new Error("Unexpected ordinary-helper export request");
}

const [[entryPath, main], ...modules] = pinnedFixture();
const bytes = (value: Uint8Array) => ({ $hex: Buffer.from(value).toString("hex") });
const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
  join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
const captured = Bun.spawnSync([oracle, "--ordinary-helper-exports"], {
  stdin: Buffer.from(JSON.stringify({
    protocol: request.protocol,
    inputs: {
      source: bytes(main),
      entry_path: entryPath,
      fixture_paths: modules.map(([path]) => path),
      fixture_sources: modules.map(([, source]) => bytes(source)),
      target,
    },
  })),
  stdout: "pipe",
  stderr: "pipe",
});
if (captured.exitCode !== 0) throw new Error(captured.stderr.toString());
await Bun.write(Bun.stdout, captured.stdout);
