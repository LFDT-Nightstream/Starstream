import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";
import { sourceBundle } from "./source";

export async function observeNativeExport(bundle: { entry: string; files: readonly (readonly [string, string])[] }) {
  const request = await Bun.stdin.json() as {
    protocol: string;
    inputs: { entry: string; invocations: { CallExport: { name: string; arguments: unknown[] } }[] };
  };
  if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
  const [invocation, ...remaining] = request.inputs.invocations;
  if (!invocation || remaining.length || request.inputs.entry !== bundle.entry) {
    throw new Error("Expected one invocation of the fixture entry");
  }
  const call = invocation.CallExport;
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--graph-run"], {
    stdin: Buffer.from(JSON.stringify({
      protocol: request.protocol,
      inputs: {
        source: { $hex: Buffer.from(JSON.stringify(bundle)).toString("hex") },
        actions: [{ CallScript: call }],
      },
    })),
    stdout: "pipe", stderr: "pipe",
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const answer = JSON.parse(result.stdout.toString()) as {
    end: string;
    cells?: { outcome: string; observations: string[] };
    readings?: unknown[];
  };
  if (!answer.cells) {
    console.log(JSON.stringify(answer));
  } else {
    const [observation, ...extra] = answer.cells.observations;
    const match = /^script:run:i64:(-?\d+)$/.exec(observation ?? "");
    if (extra.length || !match) throw new Error("Expected one i64 return from run");
    console.log(JSON.stringify({
      end: answer.end,
      cells: {
        outcome: answer.cells.outcome, reason: "",
        guest_outcome: { Returned: { ty: "I64", value: JSON.rawJSON(match[1]), resources: {} } },
      },
      readings: answer.readings ?? [],
    }));
  }
}

if (import.meta.main) await observeNativeExport(await sourceBundle());
