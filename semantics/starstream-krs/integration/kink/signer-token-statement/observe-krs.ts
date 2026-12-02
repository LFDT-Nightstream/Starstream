import { join } from "node:path";
import { stringifyInterleaverJson } from "../handoffs/interleave";
import { interleaveLoadedGuest, type LoadedReplayInput } from "../mixed-token-replay/observe-krs";

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: LoadedReplayInput };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");

const { steps, statement } = await interleaveLoadedGuest(inputs, {
  script: "confirm_payment", replies: [{ Result: { id: 0, value: "Unit" } }],
});
const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
  join(import.meta.dir, "../handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
const checked = Bun.spawnSync([oracle, "--signer-token-trace"], {
  stdin: Buffer.from(stringifyInterleaverJson({ protocol, inputs: { steps, statement } })),
  stdout: "pipe",
  stderr: "pipe",
});
if (checked.exitCode !== 0) throw new Error(checked.stderr.toString().trim());
process.stdout.write(checked.stdout);
