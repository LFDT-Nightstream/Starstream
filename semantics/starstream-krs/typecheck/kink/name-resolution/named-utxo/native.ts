import { join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../krs-run";
import { dependency, entry, fixtureRoot, testLabel } from "./source";

type RunTest = { module: string; index: number };
const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry: string; invocations: { RunTest: RunTest }[] };
};
if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
const [invocation, ...additional] = request.inputs.invocations;
if (request.inputs.entry !== entry || invocation?.RunTest.module !== entry || invocation.RunTest.index !== 0 || additional.length) {
  throw new Error("Expected the imported UTXO embedded test");
}
const bytes = async (file: string) => ({ $hex: Buffer.from(await Bun.file(join(fixtureRoot, file)).arrayBuffer()).toString("hex") });
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const result = Bun.spawnSync([oracle, "--embedded-test"], {
  stdin: Buffer.from(JSON.stringify({
    protocol: request.protocol,
    inputs: {
      source: await bytes(entry), entry_path: entry, workspace: true,
      fixture_paths: [dependency], fixture_sources: [await bytes(dependency)],
      test_name: testLabel, scalar_events: true,
    },
  })),
  stdout: "pipe", stderr: "pipe",
});
if (result.exitCode !== 0) throw new Error(result.stderr.toString());
const answer = parseExactJson(result.stdout.toString()) as {
  end: string; cells?: { outcome: string; scalar_events?: { abi: string; name: string; values: unknown[] }[] };
};
if (answer.end !== "final" || answer.cells?.outcome !== "returned" || answer.cells.scalar_events === undefined) {
  throw new Error("Expected native completion with scalar events");
}
const application_events = answer.cells.scalar_events.map(({ abi, name, values }) => {
  if (abi !== "observations" || name !== "value") throw new Error(`Unexpected event ${abi}/${name}`);
  return { Emit: {
    process: { Coordinator: { id: 0, declaration: { EmbeddedTest: invocation.RunTest } } },
    declaration: { AbiEvent: { module: entry, abi: "Observations", name: "Value" } },
    values,
  } };
});
console.log(JSON.stringify({
  end: "final", cells: { outcome: "completed", reason: "", guest: { trace: { application_events } } }, readings: [],
}));
