import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { fixtures } from "./fixtures";

type Entry = keyof typeof fixtures;
type Request = {
  protocol: string;
  inputs: { entry: Entry; invocations: { RunTest: { module: string; index: number } }[] };
};
type NativeAnswer = {
  end: string;
  cells?: { outcome: string; scalar_events?: { abi: string; name: string; values: unknown[] }[] };
};

const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as Request;
const [action, ...rest] = inputs.invocations;
const name = fixtures[inputs.entry]?.[action?.RunTest?.index];
if (protocol !== "kink-implementation/6" || rest.length || action?.RunTest.module !== inputs.entry || !name) {
  throw Error("Expected a declared value-match test invocation");
}
const source = Buffer.from(await Bun.file(join(import.meta.dir,inputs.entry)).arrayBuffer());
const executable = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const run = Bun.spawnSync([executable,"--embedded-test"], { stdin: Buffer.from(JSON.stringify({
  protocol, inputs: { source: { $hex: source.toString("hex") }, entry_path: inputs.entry, test_name: name, scalar_events: true },
})) });
if (run.exitCode !== 0) throw Error(run.stderr.toString());
const answer = parseExactJson(run.stdout.toString()) as NativeAnswer;
const events = answer.cells?.scalar_events;
if (answer.end !== "final" || answer.cells?.outcome !== "returned" || !events) {
  throw Error("Expected the native embedded test to return");
}
const elements = events.map((event,index) => {
  if (event.abi !== "trace" || event.name !== "mark" || event.values.length !== 1) {
    throw Error("Expected a scalar Trace.Mark application event");
  }
  return { index, depth: index, rule: null, side: null, value: event.values[0] };
});
console.log(JSON.stringify({
  end: "final",
  cells: { outcome: "completed", reason: "" },
  observations: {
    schema: "krs-observations/1",
    channels: [{name:"scalar-event-values",kind:"log",elements,closed:"end",open:null}],
  },
  readings: [],
}));
