import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";
import { sourceBundle, tupleBundle } from "./source";

const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry: string; invocations: { CallExport: { name: string; arguments: unknown[] } }[] };
};
if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
const bundle = request.inputs.entry === "tuple.star" ? await tupleBundle() : await sourceBundle();
const [invocation, ...remaining] = request.inputs.invocations;
if (!invocation || remaining.length || request.inputs.entry !== bundle.entry) throw new Error("Expected one fixture invocation");
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const result = Bun.spawnSync([oracle, "--graph-run"], {
  stdin: Buffer.from(JSON.stringify({
    protocol: request.protocol,
    inputs: {
      source: { $hex: Buffer.from(JSON.stringify(bundle)).toString("hex") },
      actions: [{ CallScript: invocation.CallExport }],
    },
  })),
  stdout: "pipe", stderr: "pipe",
});
if (result.exitCode !== 0) throw new Error(result.stderr.toString());
const answer = JSON.parse(result.stdout.toString()) as {
  end: string;
  cells?: { outcome: string; observations: string[] };
};
if (!answer.cells) throw new Error(`Native runtime returned ${answer.end}`);
const [observation, ...extra] = answer.cells.observations;
if (extra.length || !observation) throw new Error("Expected exactly one native return");
const scalar = /^script:run:i64:(-?\d+)$/.exec(observation);
const tuple = /^script:rotated:tuple:\[bool:(true|false),u8:(\d+)\]$/.exec(observation);
const returned = scalar ? {
  ty: "I64", value: JSON.rawJSON(scalar[1]), resources: {},
} : tuple ? {
  ty: { Tuple: { members: { More: { head: "Bool", rest: { More: { head: "U8", rest: "End" } } } } } },
  value: { Tuple: { members: [tuple[1] === "true", Number(tuple[2])] } }, resources: {},
} : undefined;
if (returned === undefined) throw new Error(`Unexpected native return ${observation}`);
console.log(JSON.stringify({
  end: answer.end, cells: { outcome: answer.cells.outcome, reason: "", guest_outcome: { Returned: returned } }, readings: [],
}));
