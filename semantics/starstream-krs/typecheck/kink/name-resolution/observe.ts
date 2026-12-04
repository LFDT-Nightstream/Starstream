import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../run";

const diagnosticFamilies = new Map([
  ["unbound-name", "type:entry:E0001"],
  ["duplicate-import-binding", "type:entry:E0013"],
  ["function-already-defined", "type:entry:E0013"],
  ["duplicate-module-namespace", "type:entry:E0063"],
  ["unknown-imported-declaration", "type:entry:E0037"],
  ["unknown-record-constructor", "type:entry:E0016"],
  ["missing-record-field", "type:entry:E0020"],
  ["unknown-parameter-type", "type:entry:E0011"],
  ["unknown-namespace", "type:entry:E0017"],
]);

function nativeDiagnostic(request: string): string {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--graph-check"], {
    stdin: Buffer.from(request), stdout: "pipe", stderr: "pipe",
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const answer = JSON.parse(result.stdout.toString()) as { end: string; refused?: { reason: string } };
  if (answer.end !== "rejected" || !answer.refused) throw new Error(`Expected a native diagnostic, got ${answer.end}`);
  return answer.refused.reason;
}

async function krsDiagnostic(inputs: WorkspaceFixture): Promise<string> {
  const result = checkGraph(await loadFixtureGraph(inputs));
  if (result.class !== "refused" || result.cells.outcome !== "rejected") {
    throw new Error(`Expected a checker rejection, got ${result.class}/${result.cells.outcome}`);
  }
  const family = diagnosticFamilies.get(result.reason ?? "");
  if (!family) throw new Error(`Unexpected checker diagnostic ${result.reason}`);
  return family;
}

try {
  const raw = await Bun.stdin.text();
  const request = JSON.parse(raw) as { protocol: string; inputs: WorkspaceFixture };
  if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
  const diagnostic = Bun.argv[2] === "--native"
    ? nativeDiagnostic(raw)
    : await krsDiagnostic(request.inputs);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
}
