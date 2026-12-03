import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { eventIdentity, type EventDeclaration } from "../../../../typed-ast/event";
import { interpretProgram } from "../../../run";

const scenarios = {
  "private-storage-events.star": { event: "Read", arity: 1, count: 2, method: "get", retired: false },
  "private-resume-call.star": { event: "Continued", arity: 0, count: 1, method: "close", retired: true },
};

type Scenario = (typeof scenarios)[keyof typeof scenarios];
type Invocation = { CallExport: { name: string; arguments: unknown[] } };
type NativeEvent = { abi: string; name: string; values: unknown[] };
type GuestEvent = { Emit: { declaration: EventDeclaration; process: { Utxo?: { id: number } }; values: unknown[] } };
type Methods = "End" | { Method: { name: string; rest: Methods } };
type InstanceEvent = { Suspend?: { handle: number; methods: Methods }; Retire?: { handle: number } };
type Outcome = { outcome: string; reason: string; observations: string[] };

async function native(protocol: string, entry: string, name: string, scenario: Scenario): Promise<Outcome> {
  const source = Buffer.from(await Bun.file(join(import.meta.dir, entry)).arrayBuffer());
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--embedded-test"], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
      source: { $hex: source.toString("hex") }, entry_path: entry, script_name: name, scalar_events: true,
    } })),
    stdout: "pipe", stderr: "pipe",
  });
  if (result.exitCode !== 0) throw Error(result.stderr.toString());
  const answer = parseExactJson(result.stdout.toString()) as {
    end: string; cells?: { outcome: string; scalar_events?: NativeEvent[] };
  };
  const events = answer.cells?.scalar_events;
  if (answer.end !== "final" || answer.cells?.outcome !== "returned" || events?.length !== scenario.count) {
    throw Error("Expected native script return with the declared number of observations");
  }
  const observations = events.map(({ abi, name, values }) => {
    if (abi !== "observation" || name !== scenario.event.toLowerCase() || values.length !== scenario.arity) {
      throw Error("Unexpected native application event");
    }
    return JSON.stringify({ event: name, values });
  });
  return { outcome: "completed", reason: "", observations };
}

function krs(program: unknown, action: Invocation, entry: string, scenario: Scenario): Outcome {
  const end = interpretProgram(program, [action], entry);
  if (end.class !== "finished" || end.cells.outcome !== "completed") {
    throw Error(`Unexpected KRS guest end: ${end.cells.reason ?? end.class}`);
  }
  const { trace } = end.cells.guest as { trace: {
    application_events: GuestEvent[];
    instance_events: InstanceEvent[];
  } };
  if (trace.application_events.length !== scenario.count) throw Error("Unexpected number of KRS application events");
  const suspended = trace.instance_events.flatMap(({ Suspend }) => Suspend ? [Suspend] : []);
  if (suspended.length !== scenario.count || suspended.some(({ methods }) =>
    methods === "End" || methods.Method.name !== scenario.method || methods.Method.rest !== "End"
  )) {
    throw Error("Each suspended UTXO must advertise only the public method");
  }
  const handles = suspended.map(({ handle }) => handle);
  if (new Set(handles).size !== scenario.count) throw Error("Expected distinct suspended UTXOs");
  const retired = trace.instance_events.flatMap(({ Retire }) => Retire ? [Retire.handle] : []);
  if (scenario.retired ? retired.length !== 1 || retired[0] !== handles[0] : retired.length !== 0) {
    throw Error("Unexpected UTXO retirement");
  }
  const observations = trace.application_events.map(({ Emit }, index) => {
    const { module, name } = eventIdentity(Emit.declaration);
    if (module !== entry || name !== scenario.event || Emit.values.length !== scenario.arity
        || Emit.process.Utxo?.id !== handles[index]) {
      throw Error("Expected the event from the corresponding UTXO instance");
    }
    return JSON.stringify({ event: name.toLowerCase(), values: Emit.values });
  });
  return { outcome: "completed", reason: "", observations };
}

const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as {
  protocol: string; inputs: { entry: keyof typeof scenarios; program: unknown; invocations: Invocation[] };
};
const [action, ...rest] = inputs.invocations;
const scenario = scenarios[inputs.entry];
if (protocol !== "kink-implementation/6" || !scenario || rest.length
    || action?.CallExport.name !== "invoke" || action.CallExport.arguments.length) {
  throw Error("Expected a private helper fixture invocation");
}
const mode = Bun.argv[2];
if (mode !== "--native" && mode !== "--krs") throw Error(`Unexpected observer mode ${mode}`);
const cells = mode === "--native"
  ? await native(protocol, inputs.entry, action.CallExport.name, scenario)
  : krs(inputs.program, action, inputs.entry, scenario);
console.log(JSON.stringify({ end: "final", cells, readings: [] }));
