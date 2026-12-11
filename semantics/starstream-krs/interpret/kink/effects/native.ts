import { basename, join } from "node:path";
import { packageDirectory, parseExactJson } from "../../../krs-run";
import { cases } from "./fixtures";

type ExportCall = { name: string; arguments: unknown[] };
type TestCall = { module: string; index: number };
type Invocation = { CallExport: ExportCall } | { RunTest: TestCall };
const request = await Bun.stdin.json() as {
  protocol: string;
  inputs: { entry: string; invocations: Invocation[] };
};
const { entry, invocations: [target, ...additional] } = request.inputs;
if (!target || additional.length) throw new Error("Expected one effect invocation");
const fixture = cases.find((test) => {
  if (basename(test.file) !== entry) return false;
  if ("RunTest" in target) return target.RunTest.module === entry && test.test?.index === target.RunTest.index;
  return test.test === undefined && test.name === target.CallExport.name && target.CallExport.arguments.length === 0;
});
if (!fixture) throw new Error("Unknown effect fixture invocation");
const bytes = Buffer.from(await Bun.file(join(packageDirectory, fixture.file)).arrayBuffer());
const source = { $hex: bytes.toString("hex") };
const embedded = "RunTest" in target;
const mode = embedded ? ["--embedded-test"] : [];
const inputs = embedded
  ? { source, entry_path: entry, test_name: fixture.test?.nativeLabel, scalar_events: true }
  : { source, actions: [{ CallScript: target.CallExport }] };
const declaration = embedded
  ? { EmbeddedTest: target.RunTest }
  : { Declared: { module: entry, kind: "Coordinator", name: target.CallExport.name } };
const result = Bun.spawnSync([join(packageDirectory, "target/debug/starstream-native-oracle"), ...mode], {
  stdin: Buffer.from(JSON.stringify({ protocol: request.protocol, inputs })),
  stdout: "pipe",
  stderr: "pipe",
});
if (result.exitCode !== 0) throw new Error(result.stderr.toString());
const answer = parseExactJson(result.stdout.toString()) as {
  end: string;
  cells?: { outcome: string; error?: string; scalar_events?: { abi: string; name: string; values: unknown[] }[] };
  readings?: unknown[];
};
if (!answer.cells) {
  console.log(JSON.stringify(answer));
} else if (Bun.argv[2] === "--trap-kind") {
  const { outcome } = answer.cells;
  if (outcome === "unhandled-effect" || outcome === "trap") {
    console.log(JSON.stringify({
      end: answer.end,
      cells: { guest_outcome: { Trapped: { kind: outcome } } },
      readings: answer.readings ?? [],
    }));
  } else {
    console.log(JSON.stringify({ end: "could-not-apply", reason: `Invocation returned ${outcome}`, readings: [] }));
  }
} else {
  const { outcome, error, scalar_events: events = [] } = answer.cells;
  if (outcome === "returned" && answer.cells.scalar_events === undefined) {
    throw new Error("Native embedded test needs the scalar event projection");
  }
  const application_events = events.map(({ abi, name, values }) => {
    const event = fixture.event;
    if (!event || abi !== event.abi || name !== event.nativeName) {
      throw new Error(`Unexpected event identity ${abi}#${name}`);
    }
    return { Emit: {
      process: { Coordinator: { id: 0, declaration } },
      declaration: { AbiEvent: { module: entry, abi: event.sourceAbi, name: event.sourceName } },
      values,
    } };
  });
  const movedHandle = outcome === "other-runtime-error" && error?.startsWith("unknown handle index") === true;
  const stopped = outcome === "trap" || outcome === "unhandled-effect" || movedHandle;
  if (!stopped && outcome !== "returned" && outcome !== "completed") {
    throw new Error(`Unexpected native effect outcome ${outcome}`);
  }
  console.log(JSON.stringify({
    end: answer.end,
    cells: { outcome: stopped ? "trap" : "completed", reason: "", guest: { trace: { application_events } } },
    readings: answer.readings ?? [],
  }));
}
