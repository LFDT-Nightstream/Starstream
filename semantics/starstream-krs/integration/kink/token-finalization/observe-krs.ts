import { join } from "node:path";
import { stringifyInterleaverJson } from "../handoffs/interleave";
import { replayMixedGuest, type MixedReplayInput } from "../mixed-token-replay/observe-krs";
import { replayMintGuest } from "../token-replay/observe";

type Input = MixedReplayInput | (Pick<MixedReplayInput, "payment_source" | "extension"> & { script: string });
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");

const { steps, statement } = "token_source" in inputs
  ? await replayMixedGuest(inputs)
  : await replayMintGuest({ source: inputs.payment_source, extension: inputs.extension, script: inputs.script });
const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
  join(import.meta.dir, "../handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
const checked = Bun.spawnSync([oracle, "--token-finalization-trace"], {
  stdin: Buffer.from(stringifyInterleaverJson({ protocol, inputs: { steps, statement } })),
  stdout: "pipe",
  stderr: "pipe",
});
if (checked.exitCode !== 0) throw new Error(checked.stderr.toString().trim());
process.stdout.write(checked.stdout);
