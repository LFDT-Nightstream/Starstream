import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { interpretProgram } from "../../../run";
import { wrappedSource, wrapperEntry, wrapperLabel } from "./fixtures";

type Invocation = { RunTest: { module: string; index: number } };
type Methods = "End" | { Method: { name: string; rest: Methods } };
type Resource = { Live: { methods: Methods } } | { Retired: unknown };
type Outcome = { Returned?: { resources: Record<string, Resource> } };
type Output = { dropped: boolean; methodCount: number };

async function native(protocol: string): Promise<Output[]> {
  const source = await wrappedSource();
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--embedded-test"], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
      source: { $hex: Buffer.from(source).toString("hex") }, entry_path: wrapperEntry,
      test_name: wrapperLabel, scalar_events: true, utxo_outputs: true,
    } })),
  });
  if (result.exitCode !== 0) throw Error(result.stderr.toString());
  const answer = JSON.parse(result.stdout.toString()) as {
    end: string;
    cells?: { outcome: string; utxo_outputs?: { dropped: boolean; methods: string[][] }[] };
  };
  if (answer.end !== "final" || answer.cells?.outcome !== "returned" || !answer.cells.utxo_outputs) {
    throw Error(`Expected native wrapper resource outputs, received ${JSON.stringify(answer)}`);
  }
  return answer.cells.utxo_outputs.map(({ dropped, methods }) => ({ dropped, methodCount: methods.length }));
}

function krs(program: unknown, action: Invocation): Output[] {
  const end = interpretProgram(program, [action], wrapperEntry);
  const returned = (end.cells.guest_outcome as Outcome).Returned;
  if (end.class !== "finished" || end.cells.outcome !== "completed" || !returned) {
    throw Error("Expected the KRS wrapper to finish with guest resources");
  }
  return Object.values(returned.resources).map(resource => {
    if ("Retired" in resource) return { dropped: true, methodCount: 0 };
    let methodCount = 0;
    for (let methods = resource.Live.methods; methods !== "End"; methods = methods.Method.rest) {
      methodCount++;
    }
    return { dropped: false, methodCount };
  });
}

const { protocol, inputs } = parseExactJson(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { entry: string; program: unknown; invocations: Invocation[] };
};
const [action, ...rest] = inputs.invocations;
if (protocol !== "kink-implementation/6" || inputs.entry !== wrapperEntry || rest.length
    || action?.RunTest.module !== wrapperEntry || action.RunTest.index !== 0) {
  throw Error("Expected the appended test wrapper invocation");
}
const mode = Bun.argv[2];
if (mode !== "--native" && mode !== "--krs") throw Error(`Unexpected observer mode ${mode}`);
const outputs = mode === "--native" ? await native(protocol) : krs(inputs.program, action);
const observations = outputs.map(output => JSON.stringify(output)).sort();
console.log(JSON.stringify({ end: "final", cells: { outcome: "completed", reason: "", observations }, readings: [] }));
