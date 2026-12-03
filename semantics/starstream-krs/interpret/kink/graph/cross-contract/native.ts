import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { directory, entry, files } from "./fixture";

type Invocation = { CallExport: { name: string; arguments: unknown[] } } | {
  RunTest: { module: string; index: number };
};
type Request = {
  protocol: string;
  inputs: { entry: string; invocations: Invocation[] };
};
type Observation = { end: string; cells?: { outcome: string; observations: string[] }; readings?: unknown[] };

const { protocol, inputs } = await Bun.stdin.json() as Request;
const [invocation, ...remaining] = inputs.invocations;
if (protocol !== "kink-implementation/6" || inputs.entry !== entry || !invocation || remaining.length) {
  throw new Error("Expected one cross-contract invocation from main.star");
}
const isExport = "CallExport" in invocation;
if (isExport ? invocation.CallExport.name !== "run" || invocation.CallExport.arguments.length !== 0
  : invocation.RunTest.module !== entry || invocation.RunTest.index !== 0) {
  throw new Error("Unexpected workspace invocation");
}
const sources = await Promise.all(files.map(async (file) => [file, await Bun.file(join(directory, file)).text()]));
const source = { $hex: Buffer.from(JSON.stringify({ entry, files: sources })).toString("hex") };
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const run = Bun.spawnSync([oracle, "--graph-run"], {
  stdin: Buffer.from(JSON.stringify({
    protocol,
    inputs: {
      source,
      workspace: true,
      actions: isExport ? [{ CallScript: invocation.CallExport }] : ["RunTests"],
    },
  })),
  stdout: "pipe",
  stderr: "pipe",
});
if (run.exitCode !== 0) throw new Error(run.stderr.toString().trim());
const result = parseExactJson(run.stdout.toString()) as Observation;
if (result.end !== "final" || result.cells?.outcome !== "completed" || result.cells.observations.length !== 1) {
  throw new Error(`Unexpected native workspace termination ${JSON.stringify(result)}`);
}
const [reading] = result.cells.observations;
const scriptPrefix = "script:run:i64:";
let returned: { ty: string; value: unknown };
if (isExport && reading.startsWith(scriptPrefix)) {
  returned = { ty: "I64", value: parseExactJson(reading.slice(scriptPrefix.length)) };
} else if (!isExport && reading === "test:starstream:test::unit") {
  returned = { ty: "Unit", value: "Unit" };
} else {
  throw new Error(`Unexpected native workspace result ${reading}`);
}
console.log(JSON.stringify({
  end: result.end,
  cells: {
    outcome: result.cells.outcome,
    reason: "",
    guest_outcome: { Returned: { ...returned, resources: {} } },
  },
  readings: result.readings ?? [],
}));
