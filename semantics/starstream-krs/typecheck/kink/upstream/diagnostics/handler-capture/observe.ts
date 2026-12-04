import { packageDirectory } from "../../../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../../run";

type Inputs = Pick<WorkspaceFixture, "source" | "entry_path">;
type Diagnostic = { kind: "warning" | "error"; module: string; code: string };
type Report = {
  phase: "accepted" | "type-rejected" | "artifact-unsupported";
  diagnostics: Diagnostic[];
  publication?: { reason: string; executable: boolean };
};
type BodyDiagnostic = { Body: { module: string; reason: string } };
type RoutineWarning = {
  Reported: { module: string; declaration: { Routine: { name: string; warnings: { UnnecessaryDisclosure: { site: unknown } }[] } } };
};

const captureInputs = new Set(["narrowed-receiver-capture.star"]);
const executableInputs = new Set([
  "local-shadow.star", "parameter-shadow.star", "handler-outer-read.star", "tuple-pattern-capture.star",
  "assignment-unknown-name.star", "read-after-subject-mutation.star", "capture-public-read-warning.star",
  "nested-captures.star",
]);
const codes = new Map([
  ["assignment-mismatch", "E0003"],
  ["immutable-assignment", "E0004"],
  ["unbound-name", "E0001"],
  ["explicit-disclosure-required", "E0045"],
]);

async function checkerReport(inputs: Inputs): Promise<Report> {
  const graph = await loadFixtureGraph({ ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] });
  const end = checkGraph(graph);
  const { outcome, reason, warnings } = end.cells;
  const { Modules } = end.cells.typed_module_graph as { Modules: { entries: unknown[]; modules: unknown[] } };
  const executable = Modules.entries.length > 0 && Modules.modules.length > 0;
  const emptyGraph = Modules.entries.length === 0 && Modules.modules.length === 0;
  const diagnostics = (warnings as RoutineWarning[]).flatMap(({ Reported: { module, declaration } }) =>
    declaration.Routine.warnings.map(({ UnnecessaryDisclosure: warning }): Diagnostic => {
      if (module !== inputs.entry_path || declaration.Routine.name !== "run" || warning?.site === undefined) {
        throw new Error("Invalid capture warning owner");
      }
      return { kind: "warning", module, code: "W0001" };
    })
  );

  if (captureInputs.has(inputs.entry_path)) {
    if (end.class !== "refused" || outcome !== "unsupported" || reason !== "handler-capture" || !emptyGraph) {
      throw new Error(`Expected capture refusal with an empty checked graph, got ${end.class}/${outcome}/${reason}`);
    }
    if (diagnostics.length !== 0) throw new Error("Unexpected warning count at narrowed receiver capture");
    return { phase: "artifact-unsupported", diagnostics, publication: { reason, executable } };
  }
  if (executableInputs.has(inputs.entry_path)) {
    if (end.class !== "finished" || outcome !== "completed" || !executable) {
      throw new Error(`Checker did not publish this accepted input: ${end.class}/${outcome}/${reason}`);
    }
    const warningCount = inputs.entry_path === "capture-public-read-warning.star" ? 1 : 0;
    if (diagnostics.length !== warningCount) throw new Error("Unexpected warning count at capture publication");
    return { phase: "accepted", diagnostics };
  }
  if (end.class !== "refused" || outcome !== "rejected" || !emptyGraph) {
    throw new Error(`Expected a static checker rejection, got ${end.class}/${outcome}/${reason}`);
  }
  const failures = end.cells.module_diagnostics as BodyDiagnostic[];
  if (failures.length !== 1 || failures[0].Body.reason !== reason) {
    throw new Error("Expected one matching primary graph diagnostic");
  }
  for (const { Body } of failures) {
    const code = codes.get(Body.reason);
    if (!code) throw new Error("Unmapped checker diagnostic " + Body.reason);
    diagnostics.push({ kind: "error", module: Body.module, code });
  }
  return { phase: "type-rejected", diagnostics };
}

function nativeReport(request: string): Report {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? `${packageDirectory}target/debug/starstream-native-oracle`;
  const result = Bun.spawnSync([oracle, "--disclosure-warning-diagnostics"], { stdin: Buffer.from(request) });
  if (!result.success) throw new Error(result.stderr.toString());
  const { reports } = JSON.parse(result.stdout.toString()) as { reports: (Report & { facet: string })[] };
  const graph = reports.find((report) => report.facet === "graph");
  if (!graph) throw new Error("Pinned native checker did not report its graph result");
  return graph;
}

const request = await Bun.stdin.text();
const { protocol, inputs } = JSON.parse(request) as { protocol: string; inputs: Inputs };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK implementation protocol");
const { phase, diagnostics, publication } = Bun.argv[2] === "--native"
  ? nativeReport(request)
  : await checkerReport(inputs);
const diagnostic = JSON.stringify({
  phase, diagnostics: diagnostics.map(({ kind, module, code }) => ({ kind, module, code })), publication,
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
