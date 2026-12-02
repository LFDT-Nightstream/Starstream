import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { workspaces } from "./fixtures";

type Invocation = { CallExport: { name: string; arguments: unknown[] } };
const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry: keyof typeof workspaces; invocations: Invocation[] };
};
const { entry, invocations } = request.inputs;
const fixture = workspaces[entry];
const target = invocations[0]?.CallExport;
if (!fixture || invocations.length !== 1 || !target) throw new Error("Expected one fixture export invocation");
const bundle = {
  entry,
  files: await Promise.all(fixture.files.map(async (file) => [file, await Bun.file(join(fixture.root, file)).text()])),
};
const oracle = Bun.spawnSync([join(packageDirectory, "target/debug/starstream-native-oracle"), "--graph-run"], {
  stdin: Buffer.from(JSON.stringify({
    protocol: request.protocol,
    inputs: {
      source: { $hex: Buffer.from(JSON.stringify(bundle)).toString("hex") },
      actions: [{ CallScript: target }],
    },
  })),
  stdout: "pipe",
  stderr: "pipe",
});
if (oracle.exitCode !== 0) throw new Error(oracle.stderr.toString());
const answer = JSON.parse(oracle.stdout.toString()) as {
  end: string;
  cells?: { outcome: string; observations: string[] };
  readings?: unknown[];
};
if (!answer.cells) {
  console.log(JSON.stringify(answer));
} else {
  const prefix = `script:${target.name}:i64:`;
  const [result, ...extra] = answer.cells.observations;
  if (extra.length || !result?.startsWith(prefix)) throw new Error(`Expected one scalar export result, got ${JSON.stringify(answer.cells)}`);
  const value = parseExactJson(result.slice(prefix.length));
  console.log(JSON.stringify({
    end: answer.end,
    cells: {
      outcome: answer.cells.outcome,
      reason: "",
      guest_outcome: { Returned: { ty: "I64", value, resources: {} } },
    },
    readings: answer.readings ?? [],
  }));
}
