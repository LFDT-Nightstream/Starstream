import { join } from "node:path";
import { packageDirectory } from "../../krs-run";
import { withWorkspaceFixture } from "../../syntax/kink/workspace-fixture";

type NativeCheck = { end: string; refused?: { reason: string } };

export function observeNativeCheck(source: string, entry: string): NativeCheck {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const response = Bun.spawnSync([oracle, "--graph-check"], {
    stdin: Buffer.from(JSON.stringify({
      protocol: "kink-implementation/6",
      inputs: { source: { $hex: Buffer.from(source).toString("hex") }, entry_path: entry },
    })),
  });
  if (response.exitCode !== 0) throw new Error(response.stderr.toString());

  return JSON.parse(response.stdout.toString()) as NativeCheck;
}

export function nativeDiagnosticCategory(answer: NativeCheck, categories: Record<string, string>): string {
  const diagnostics = new Set(answer.refused?.reason.split("|"));
  const code = /^type:entry:(E\d{4})$/.exec([...diagnostics][0] ?? "")?.[1];
  const reason = diagnostics.size === 1 && code ? categories[code] : undefined;
  if (answer.end !== "rejected" || !reason) throw new Error(JSON.stringify(answer));
  return reason;
}

export async function compareNativeDiagnostic(entry: string, categories: Record<string, string>) {
  const request = await Bun.stdin.json() as { protocol: string; inputs: { pgm?: { $text: string } } };
  const source = request.inputs.pgm?.$text;
  if (request.protocol !== "kink-implementation/6" || typeof source !== "string") {
    throw new Error("Expected exact Starstream source");
  }
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  const answer = oracle
    ? await withWorkspaceFixture({
      entry_path: entry,
      source: { $hex: Buffer.from(source).toString("hex") },
      fixture_paths: [],
      fixture_sources: [],
      workspace: false,
    }, (_root, path) => {
      const response = Bun.spawnSync([oracle, path]);
      if (response.exitCode !== 0) throw new Error(response.stderr.toString());
      return JSON.parse(response.stdout.toString()) as NativeCheck;
    })
    : observeNativeCheck(source, entry);
  if (answer.end === "final") {
    console.log(JSON.stringify(answer));
    return;
  }
  const reason = nativeDiagnosticCategory(answer, categories);
  console.log(JSON.stringify({
    end: "rejected", refused: { end: "crate::configuration::rejected", reason }, readings: [],
  }));
}
