import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { interpretProgram } from "../../run";
import { cases, modules, repository } from "./fixtures";

type Invocation = { RunTest: { module: string; index: number } };
type Event = { abi: string; name: string; values: unknown[] };
type Output = { methods: string[][]; dropped: boolean };
type Methods = "End" | { Method: { name: string; rest: Methods } };
type GuestReturn = { Returned: { resources: Record<string, { Live: { methods: Methods } }> } };

const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { entry: string; invocations: Invocation[]; program: unknown };
};
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
const [action, ...otherActions] = inputs.invocations;
const fixture = cases.find(({ entry, index }) =>
  entry === inputs.entry && entry === action?.RunTest?.module && index === action.RunTest.index);
if (!fixture || otherActions.length) throw new Error("Expected one original UTXO test invocation");
const { entry, label } = fixture;

function methodsByDigest(outputs: Output[]) {
  return outputs.map(({ dropped, methods }) => JSON.stringify({
    dropped, methods: methods.map((words) => words.join(",")).sort(),
  }));
}

function digestMethods(methods: Methods): string[][] {
  const result: string[][] = [];
  while (methods !== "End") {
    const digest = Buffer.from(new Bun.CryptoHasher("sha256").update(methods.Method.name).digest());
    result.push([0, 8, 16, 24].map((offset) => digest.readBigUInt64LE(offset).toString()));
    methods = methods.Method.rest;
  }
  return result;
}

async function native() {
  const { directory, companions } = modules[entry];
  const root = join(repository, directory);
  const bytes = async (file: string) => ({ $hex: Buffer.from(await Bun.file(join(root, file)).arrayBuffer()).toString("hex") });
  const result = Bun.spawnSync([
    Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle"), "--embedded-test",
  ], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
      source: await bytes(entry), entry_path: entry, test_name: label, scalar_events: true, utxo_outputs: true,
      workspace: companions.length > 0, fixture_paths: companions, fixture_sources: await Promise.all(companions.map(bytes)),
    } })), stdout: "pipe", stderr: "pipe",
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const answer = parseExactJson(result.stdout.toString()) as {
    end: string; cells?: { outcome: string; scalar_events?: Event[]; utxo_outputs?: Output[] };
  };
  if (answer.end !== "final" || answer.cells?.outcome !== "returned" ||
      !answer.cells.utxo_outputs || !answer.cells.scalar_events) throw new Error(`No native return for ${label}`);
  return { events: answer.cells.scalar_events, outputs: answer.cells.utxo_outputs };
}

function events(events: Event[]) {
  return events.map(({ abi, name, values }) => {
    if (abi !== "observations" || name !== "value") throw new Error(`Unexpected native event ${abi}/${name}`);
    return { Emit: {
      process: { Coordinator: { id: 0, declaration: { EmbeddedTest: action.RunTest } } },
      declaration: { AbiEvent: { module: entry, abi: "Observations", name: "Value" } }, values,
    } };
  });
}

const mode = Bun.argv[2];
let cells;
if (mode === "--krs-outputs") {
  const end = interpretProgram(inputs.program, [action], entry);
  const returned = end.cells.guest_outcome as GuestReturn | undefined;
  if (end.class !== "finished" || !returned || !("Returned" in returned)) {
    throw new Error(`KRS did not return for ${label}`);
  }
  const outputs = Object.values(returned.Returned.resources).map(({ Live }) => {
    if (!Live) throw new Error(`Expected a suspended output in ${label}`);
    return { dropped: false, methods: digestMethods(Live.methods) };
  });
  cells = { observations: methodsByDigest(outputs) };
} else if (mode === "--native-outputs") {
  const { outputs } = await native();
  cells = { observations: methodsByDigest(outputs) };
} else if (mode === "--native-events") {
  const observation = await native();
  cells = { outcome: "completed", reason: "", guest: { trace: { application_events: events(observation.events) } } };
} else {
  throw new Error(`Unknown public UTXO observation ${mode}`);
}
console.log(JSON.stringify({ end: "final", cells, readings: [] }));
