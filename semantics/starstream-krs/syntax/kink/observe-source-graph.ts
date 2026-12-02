import { join } from "node:path";
import { packageDirectory } from "../../krs-run";
import { declaresContract, importPaths, ModuleGraphError, type ModuleGraphDiagnostic } from "../module-graph";
import { loadFixtureGraph, type WorkspaceFixture } from "./workspace-fixture";

type ModuleSummary = { declares_contract: boolean; imports: string[] } | { wasm: { $hex: string } };
type GraphDiagnostic = ModuleGraphDiagnostic | { kind: "parse"; path: string };
type ResolvedGraph = {
  outcome: "resolved";
  modules: Record<string, ModuleSummary>;
  entries: string[];
  topological_order: string[];
  reachable_from_entry: string[];
};
type Graph = ResolvedGraph | { outcome: "rejected"; diagnostics: GraphDiagnostic[] };
type Request = { protocol: "kink-implementation/6"; inputs: WorkspaceFixture };

async function observeKrs(inputs: WorkspaceFixture): Promise<Graph> {
  try {
    const { Modules: { modules, entries } } = await loadFixtureGraph(inputs);
    const summary = new Map<string, ModuleSummary>();
    for (const node of modules) {
      const id = "Wasm" in node ? node.Wasm.id : node.Module.id;
      if (summary.has(id)) throw new Error(`Repeated module ${id}`);
      if ("Wasm" in node) {
        summary.set(id, { wasm: node.Wasm.bytes });
        continue;
      }
      const { source, imports } = node.Module;
      const paths = new Map(imports.$map);
      const targets = [...importPaths(source)].map(path => {
        const target = paths.get(path);
        if (target === undefined) throw new Error(`Missing resolved import ${path} in ${id}`);
        if (!summary.has(target)) throw new Error(`${id} precedes dependency ${target}`);
        return target;
      });
      summary.set(id, { declares_contract: declaresContract(source), imports: targets });
    }

    const reachable = new Set<string>();
    const pending = [inputs.entry_path];
    while (pending.length > 0) {
      const id = pending.pop()!;
      if (reachable.has(id)) continue;
      const module = summary.get(id);
      if (!module) throw new Error(`Missing module ${id}`);
      reachable.add(id);
      if ("imports" in module) pending.push(...module.imports);
    }
    return {
      outcome: "resolved",
      modules: Object.fromEntries(summary),
      entries: entries.toSorted(),
      topological_order: [...summary.keys()],
      reachable_from_entry: [...reachable].sort(),
    };
  } catch (error) {
    if (!(error instanceof ModuleGraphError)) throw error;
    return { outcome: "rejected", diagnostics: error.diagnostics };
  }
}

function observeNative(request: Request): Graph {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--module-graph"], {
    stdin: Buffer.from(JSON.stringify(request)),
    stdout: "pipe",
    stderr: "pipe",
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const answer = JSON.parse(result.stdout.toString());
  if (answer.end !== "final" || !["resolved", "rejected"].includes(answer.cells?.outcome)) {
    throw new Error(`Native source loader did not observe the graph: ${JSON.stringify(answer)}`);
  }
  return answer.cells as Graph;
}

const string = (value: string) => ({ $string: value });
const constructor = (name: string, ...fields: unknown[]) =>
  ({ $ctor: { [`starstream_diagnostic_input::source_graph::${name}`]: fields } });

function diagnosticTerm(diagnostic: GraphDiagnostic) {
  switch (diagnostic.kind) {
    case "read":
    case "unknown-extension": {
      const site = diagnostic.importer === null
        ? constructor("DiagnosticSite::Root")
        : constructor("DiagnosticSite::Import", diagnostic.importer);
      const name = diagnostic.kind === "read" ? "Diagnostic::Read" : "Diagnostic::UnknownExtension";
      return constructor(name, string(diagnostic.path), site);
    }
    case "non-relative":
      return constructor("Diagnostic::NonRelative", string(diagnostic.path), diagnostic.importer);
    case "cycle":
      return constructor("Diagnostic::Cycle", diagnostic.chain.map(string));
    case "parse":
      return constructor("Diagnostic::Parse", string(diagnostic.path));
  }
}

function encodeGraph(graph: Graph) {
  if (graph.outcome === "rejected") {
    return {
      outcome: graph.outcome,
      modules: { $map: [] },
      entries: [],
      topological_order: [],
      reachable_from_entry: [],
      diagnostics: graph.diagnostics.map(diagnosticTerm),
    };
  }
  const modules = Object.entries(graph.modules).map(([id, summary]) => [
    string(id), "wasm" in summary
      ? constructor("Summary::Wasm", summary.wasm)
      : constructor("Summary::Module", summary.declares_contract, summary.imports.map(string)),
  ]);
  return {
    outcome: graph.outcome,
    modules: { $map: modules },
    entries: graph.entries.map(string),
    topological_order: graph.topological_order.map(string),
    reachable_from_entry: graph.reachable_from_entry.map(string),
    diagnostics: [],
  };
}

try {
  const request = await Bun.stdin.json() as Request;
  if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
  const mode = Bun.argv[2];
  if (mode !== "--krs" && mode !== "--native") throw new Error("Expected --krs or --native");
  const graph = mode === "--krs" ? await observeKrs(request.inputs) : observeNative(request);
  console.log(JSON.stringify({ end: "final", cells: encodeGraph(graph), readings: [] }));
} catch (error) {
  const reason = error instanceof Error ? error.message : String(error);
  console.log(JSON.stringify({ end: "could-not-apply", reason, readings: [] }));
}
