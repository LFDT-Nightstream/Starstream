import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { interpretProgram } from "../../run";
import { cases, entry, source } from "./fixtures";

type Invocation = { RunTest: { module: string; index: number } };
type Output = { dropped: boolean; methods: string[][] };
type Methods = "End" | { Method: { name: string; rest: Methods } };
type Resource = { Live: { methods: Methods } } | { Retired: unknown };
type GuestReturn = { Returned: { resources: Record<string, Resource> } };
type GuestTrap = { Trapped: { kind: string } };
type Cells = { outcome: string; reason: string; observations: string[] };

function returned(outputs: Output[]): Cells {
  const observations = outputs.map(({ dropped, methods }) => JSON.stringify({
    dropped, methods: methods.map((words) => words.join(",")).sort(),
  }));
  return { outcome: "completed", reason: "", observations };
}

function trapped(kind: string): Cells {
  return { outcome: "trap", reason: "", observations: [kind] };
}

function output(resource: Resource): Output {
  if ("Retired" in resource) return { dropped: true, methods: [] };
  if (!("Live" in resource)) throw new Error("Expected a suspended or retired resource");
  const methods: string[][] = [];
  for (let current = resource.Live.methods; current !== "End"; current = current.Method.rest) {
    const digest = Buffer.from(new Bun.CryptoHasher("sha256").update(current.Method.name).digest());
    methods.push([0, 8, 16, 24].map((offset) => digest.readBigUInt64LE(offset).toString()));
  }
  return { dropped: false, methods };
}

async function native(protocol: string, label: string): Promise<Cells> {
  const bytes = Buffer.from(await Bun.file(source).arrayBuffer());
  const result = Bun.spawnSync([
    Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle"), "--embedded-test",
  ], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
      source: { $hex: bytes.toString("hex") }, entry_path: entry, test_name: label,
      scalar_events: true, utxo_outputs: true,
    } })),
    stdout: "pipe", stderr: "pipe",
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const answer = JSON.parse(result.stdout.toString()) as {
    end: string; cells: { outcome: string; error?: string; scalar_events?: unknown[]; utxo_outputs?: Output[] };
  };
  if (answer.end !== "final") throw new Error(`No native end for ${label}`);
  const { outcome, error, scalar_events, utxo_outputs } = answer.cells;
  if (outcome === "trap" && error === "wasm `unreachable` instruction executed") return trapped("explicit-error");
  if (outcome !== "returned" || !utxo_outputs || !scalar_events || scalar_events.length) {
    throw new Error(`Unexpected native outcome for ${label}: ${JSON.stringify(answer.cells)}`);
  }
  return returned(utxo_outputs);
}

function krs(program: unknown, action: Invocation): Cells {
  const end = interpretProgram(program, [action], entry);
  const result = end.cells.guest_outcome as GuestReturn | GuestTrap;
  if (end.class !== "finished") throw new Error(`Unexpected KRS end: ${end.reason ?? end.class}`);
  if (end.cells.outcome === "trap" && "Trapped" in result) return trapped(result.Trapped.kind);
  if (end.cells.outcome !== "completed" || !("Returned" in result)) throw new Error("Expected a KRS guest return");
  const configuration = end.cells.guest as { trace: { application_events: unknown[] } };
  if (configuration.trace.application_events.length) throw new Error("Unexpected KRS application events");
  return returned(Object.values(result.Returned.resources).map(output));
}

const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as {
  protocol: string; inputs: { program: unknown; entry: string; invocations: Invocation[] };
};
const [action, ...rest] = inputs.invocations;
const selection = action?.RunTest;
const fixture = selection === undefined ? undefined : cases[selection.index];
if (protocol !== "kink-implementation/6" || inputs.entry !== entry || selection?.module !== entry ||
    !fixture || rest.length) throw new Error("Expected one resource-result case invocation");
const mode = Bun.argv[2];
if (mode !== "--native" && mode !== "--krs") throw new Error(`Unexpected observer mode ${mode}`);
const cells = mode === "--native" ? await native(protocol, fixture.label) : krs(inputs.program, action);
console.log(JSON.stringify({ end: "final", cells, readings: [] }));
