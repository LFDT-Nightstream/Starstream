import { join } from "node:path";
import { packageDirectory } from "../../../../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../../../run";

type Inputs = Pick<WorkspaceFixture, "source" | "entry_path">;
type BodyDiagnostic = { Body: { module: string; reason: string } };

const request = await Bun.stdin.text();
const { protocol, inputs } = JSON.parse(request) as { protocol: string; inputs: Inputs };
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
const { source, entry_path } = inputs;
const mode = Bun.argv[2];

function nativeSource() {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--disclosure-warning-diagnostics"], { stdin: Buffer.from(request) });
  if (!result.success) throw new Error(result.stderr.toString());
  const { reports } = JSON.parse(result.stdout.toString()) as {
    reports: { facet: string; phase: string; diagnostics: { kind: string; module: string; code: string }[] }[];
  };
  const report = reports.find(({ facet }) => facet === "graph");
  if (!report) throw new Error("Pinned native source graph result missing");
  return { phase: report.phase, diagnostics: report.diagnostics.map(({ kind, module, code }) => ({ kind, module, code })) };
}

function nativeComponent() {
  const oracle = Bun.env.STARSTREAM_NATIVE_COMPONENT_ORACLE ?? join(packageDirectory,
    "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-ordinary-helper-exports-oracle");
  const result = Bun.spawnSync([oracle, "--ordinary-helper-exports"], { stdin: Buffer.from(JSON.stringify({
    protocol, inputs: { source, entry_path, target: { name: "only-validate-unused-export", arguments: [] } },
  })) });
  if (result.success) {
    const observed = JSON.parse(result.stdout.toString()) as { end: string; refused?: { reason: string } };
    if (observed.end !== "rejected" || observed.refused?.reason !== "unknown-export") {
      throw new Error("Native component observer did not stop at the absent export");
    }
    return { phase: "component-validated", lookup: observed.refused.reason };
  }
  const failure = result.stderr.toString().trim();
  const prefix = "Error: native helper compilation: ";
  if (!failure.startsWith(prefix)) throw new Error("Unexpected native stage failure: " + failure);
  const diagnostics = [...failure.slice(prefix.length).matchAll(
    /CompileError \{ message: "([^"]+)", span: (\d+)\.\.(\d+), module: Some\(ModuleId\((\d+)\)\) \}/g
  )].map(([, message, start, end, module]) => ({ message, module: Number(module), start: Number(start), end: Number(end) }));
  if (diagnostics.length === 0 || diagnostics.length !== failure.split("CompileError {").length - 1) {
    throw new Error("Could not decode all native compilation diagnostics");
  }
  return { phase: "codegen-rejected", diagnostics };
}

async function krsSource() {
  const graph = await loadFixtureGraph({ source, entry_path, workspace: false, fixture_paths: [], fixture_sources: [] });
  const result = checkGraph(graph);
  const { outcome, reason, module_diagnostics } = result.cells;
  const { Modules } = result.cells.typed_module_graph as { Modules: { entries: unknown[]; modules: unknown[] } };
  if (result.class === "finished" && outcome === "completed" && Modules.entries.length > 0 && Modules.modules.length > 0) {
    return { phase: "accepted", diagnostics: [] };
  }
  if (result.class !== "refused" || Modules.entries.length || Modules.modules.length) {
    throw new Error(`Unexpected KRS checker result ${result.class}/${outcome}/${reason}`);
  }
  if (outcome === "unsupported") return { phase: "unsupported", reason };
  if (outcome !== "rejected") throw new Error("Unknown KRS diagnostic phase");
  const diagnostics = (module_diagnostics as BodyDiagnostic[]).map(({ Body }) => Body);
  return { phase: "type-rejected", reason, diagnostics };
}

const report = mode === "--native-source" ? nativeSource() :
  mode === "--native-component" ? nativeComponent() : await krsSource();
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(report) }, readings: [] }));
