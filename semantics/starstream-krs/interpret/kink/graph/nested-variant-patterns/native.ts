import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { fixtures } from "./fixtures";

type Entry = keyof typeof fixtures;
type Request = {
  protocol: string;
  inputs: { entry: Entry; invocations: typeof fixtures[Entry]["action"][] };
};
type Answer = {
  end: string;
  cells?: { outcome: string; scalar_events?: { abi: string; name: string; values: unknown[] }[] };
};

const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as Request;
const fixture = fixtures[inputs.entry];
const [action, ...rest] = inputs.invocations;
if (protocol !== "kink-implementation/6" || !fixture || !action || rest.length) {
  throw Error("Expected one of the nested variant invocations");
}
if ("CallExport" in fixture.action) {
  if (!("CallExport" in action) || action.CallExport.name !== fixture.action.CallExport.name || action.CallExport.arguments.length) {
    throw Error("Expected the original coordinator export invocation");
  }
} else if (!("RunTest" in action) || action.RunTest.module !== fixture.action.RunTest.module || action.RunTest.index !== 0) {
  throw Error("Expected the appended nested variant test invocation");
}

const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const source = Buffer.from(await Bun.file(join(import.meta.dir,inputs.entry)).bytes());
const result = Bun.spawnSync([oracle,"--embedded-test"],{ stdin: Buffer.from(JSON.stringify({
  protocol, inputs: { ...fixture.native, entry_path: inputs.entry, scalar_events: true, source: { $hex:source.toString("hex") } },
})) });
if (result.exitCode !== 0) throw Error(result.stderr.toString());
const answer = parseExactJson(result.stdout.toString()) as Answer;
const events = answer.cells?.scalar_events;
if (answer.end !== "final" || answer.cells?.outcome !== "returned" || !events) {
  throw Error("Expected native completion with scalar application events");
}
const elements = events.map((event,index) => {
  if (event.abi !== "observation" || event.name !== "value" || event.values.length !== 1) {
    throw Error("Unexpected native application event shape");
  }
  return { index, depth:index, rule:null, side:null, value:event.values[0] };
});
console.log(JSON.stringify({
  end:"final", cells:{ outcome:"completed", reason:"" }, readings:[],
  observations:{ schema:"krs-observations/1",
    channels:[{ name:"scalar-event-values", kind:"log", elements, closed:"end", open:null }] },
}));
