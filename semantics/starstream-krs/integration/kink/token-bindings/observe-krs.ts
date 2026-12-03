import { join } from "node:path";
import { stringifyInterleaverJson } from "../handoffs/interleave";
import { captureDetachedTokenGuest, type DetachedTokenInput } from "../loaded-token-replay/observe-krs";
import { interleaveLoadedGuest, type LoadedReplayInput } from "../mixed-token-replay/observe-krs";

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: DetachedTokenInput | LoadedReplayInput };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");

let replay;
if ("extension" in inputs) {
  const { steps, statement } = await interleaveLoadedGuest(inputs, {
    script: "confirm_payment", replies: [{ Result: { id: 0, value: "Unit" } }],
  });
  replay = { steps, statement };
} else {
  const { instances } = await captureDetachedTokenGuest(inputs);
  replay = { instances };
}
const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
  join(import.meta.dir, "../handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
const observed = Bun.spawnSync([oracle, "--token-bindings-trace"], {
  stdin: Buffer.from(stringifyInterleaverJson({ protocol, inputs: replay })),
  stdout: "pipe",
  stderr: "pipe",
});
if (observed.exitCode !== 0) throw new Error(observed.stderr.toString().trim());
process.stdout.write(observed.stdout);
