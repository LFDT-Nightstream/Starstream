import { join } from "node:path";
import { packageDirectory } from "../../../../../krs-run";

type Request = {
  protocol: string;
  inputs: { graph: { Modules: { entries: (string | { $string: string })[] } } };
};
const { protocol, inputs } = await Bun.stdin.json() as Request;
const [term, ...rest] = inputs.graph.Modules.entries;
const entry = typeof term === "string" ? term : term?.$string;
if (protocol !== "kink-implementation/6" || !entry || rest.length || !/^[a-z0-9_-]+\.star$/.test(entry)) {
  throw Error("Expected a public disclosure source fixture");
}
const source = await Bun.file(join(import.meta.dir, "fixtures", entry)).bytes();
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const run = Bun.spawnSync([oracle, "--graph-check"], { stdin: Buffer.from(JSON.stringify({
  protocol, inputs: { entry_path: entry, source: { $hex: Buffer.from(source).toString("hex") } },
})) });
if (run.exitCode !== 0) throw Error(run.stderr.toString());
const result = JSON.parse(run.stdout.toString());
if (result.end === "final") {
  console.log(JSON.stringify(result));
} else {
  const failures: Record<string, string> = {
    "type:entry:E0001": "unbound-name",
    "type:entry:E0003": "assignment-mismatch",
    "type:entry:E0006": "binary-operand-mismatch",
    "type:entry:E0045": "public-binding-requires-disclosure",
  };
  const reason = failures[result.refused?.reason];
  if (result.end !== "rejected" || !reason) throw Error(JSON.stringify(result));
  console.log(JSON.stringify({
    end: "rejected", refused: { end: "crate::module_graph::reject", reason }, readings: [],
  }));
}
