import { join } from "node:path";
import { packageDirectory } from "../../krs-run";

export function observeCoreI64(protocol: string, source: string, name: string, args: number[]) {
  const oracle = Bun.env.STARSTREAM_NATIVE_LEDGER_ORACLE ??
    join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-ledger-handoff-oracle");
  const response = Bun.spawnSync([oracle, "--checked-integer"], {
    stdin: Buffer.from(JSON.stringify({
      protocol,
      inputs: {
        source: { $hex: Buffer.from(source).toString("hex") },
        width: "i64",
        target: { name, arguments: args.map(String) },
      },
    })),
  });
  if (response.exitCode !== 0) throw new Error(response.stderr.toString());
  return response.stdout;
}
