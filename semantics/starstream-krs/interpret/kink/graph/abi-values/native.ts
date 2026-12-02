import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";

type Request = {
  protocol: string;
  inputs: { entry: string; invocations: { CallExport?: { name: string; arguments: unknown[] } }[] };
};
type Answer = {
  end: string;
  cells?: { outcome: string; scalar_events?: { abi: string; name: string; values: unknown[] }[] };
};

const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as Request;
const [action, ...rest] = inputs.invocations;
const call = action?.CallExport;
if (protocol !== "kink-implementation/6" || inputs.entry !== "abi-handoff.star"
  || call?.name !== "run" || call.arguments.length || rest.length) {
  throw Error("Expected the internal ABI value fixture export");
}

const source = Buffer.from(await Bun.file(join(import.meta.dir, inputs.entry)).bytes());
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const run = Bun.spawnSync([oracle, "--embedded-test"], {
  stdin: Buffer.from(JSON.stringify({
    protocol,
    inputs: {
      source: { $hex: source.toString("hex") },
      entry_path: inputs.entry,
      script_name: call.name,
      scalar_events: true,
    },
  })),
});
if (run.exitCode !== 0) throw Error(run.stderr.toString());
const answer = parseExactJson(run.stdout.toString()) as Answer;
const events = answer.cells?.scalar_events;
if (answer.end !== "final" || answer.cells?.outcome !== "returned" || !events) {
  throw Error("Expected native completion with application events");
}
const elements = events.map((event, index) => {
  if (event.abi !== "events" || event.name !== "read" || event.values.length !== 1) {
    throw Error("Expected scalar Events.Read");
  }
  return { index, depth: index, rule: null, side: null, value: event.values[0] };
});
console.log(JSON.stringify({
  end: "final",
  cells: { outcome: "completed", reason: "" },
  observations: {
    schema: "krs-observations/1",
    channels: [{ name: "scalar-event-values", kind: "log", elements, closed: "end", open: null }],
  },
  readings: [],
}));
