import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { packageDirectory } from "../../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";
import { moduleDiagnosticBindings } from "../module-diagnostics/observe";

const request = await Bun.stdin.text();
const { protocol, inputs } = JSON.parse(request) as {
  protocol: string;
  inputs: Omit<WorkspaceFixture, "entry_path"> & { entry_path?: string };
};
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");

if (Bun.argv[2] === "--native") {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? `${packageDirectory}target/debug/starstream-native-oracle`;
  const result = Bun.spawnSync([oracle, "--module-recovery-diagnostics"], { stdin: Buffer.from(request) });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  process.stdout.write(result.stdout);
} else {
  const entry_path = inputs.entry_path ?? "main.star";
  const graph = await loadFixtureGraph({ ...inputs, entry_path });
  const result = checkGraph(graph, moduleDiagnosticBindings());
  const diagnostics = result.cells.module_diagnostics as (
    { Body: { module: string; reason: string } } |
    { UnknownNamespace: { module: string; name: string } } |
    { Import: { module: string; issue: Record<string, { name: string }> } }
  )[];
  const artifact = result.cells.typed_module_graph as { Modules: { entries: string[]; modules: unknown[] } };
  const first = diagnostics[0];
  if (first === undefined) {
    strictEqual(result.class, "finished");
    strictEqual(result.cells.outcome, "completed");
    ok(artifact.Modules.entries.includes(entry_path));
    strictEqual(artifact.Modules.modules.length, graph.Modules.modules.length);
  } else {
    strictEqual(result.class, "refused");
    strictEqual(result.cells.outcome, "rejected");
    if ("Import" in first) {
      const reasons: Record<string, string> = {
        UnknownImportName: "unknown-imported-declaration",
        NamespaceAlreadyDefined: "duplicate-module-namespace",
        ImportBindingAlreadyDefined: "duplicate-import-binding",
        TypeAlreadyDefined: "type-already-defined",
      };
      const [issue] = Object.keys(first.Import.issue);
      ok(reasons[issue], `Unexpected module import issue ${issue}`);
      strictEqual(result.reason, reasons[issue]);
      deepStrictEqual(result.cells.module_diagnostic, first);
    } else {
      strictEqual(result.reason, "Body" in first ? first.Body.reason : "unknown-namespace");
      strictEqual(result.cells.module_diagnostic, "None");
    }
    deepStrictEqual(artifact, { Modules: { entries: [], modules: [] } });
  }
  console.log(JSON.stringify({ end: "final", cells: { diagnostics }, readings: [] }));
}
