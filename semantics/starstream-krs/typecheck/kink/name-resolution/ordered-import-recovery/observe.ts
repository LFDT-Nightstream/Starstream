import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";
import { moduleDiagnosticBindings } from "../module-diagnostics/observe";

type ImportIssue = Record<string, { name: string }>;
type Diagnostic =
  | { Import: { module: string; issue: ImportIssue } }
  | { Signature: { module: string; name: string; reason: string } }
  | { Body: { module: string; reason: string } };

const request = await Bun.stdin.text();
const { protocol, inputs } = JSON.parse(request) as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");

const declarationCases = {
  "declaration-sibling.star": { signatureNames: ["Broken"], callables: ["before", "after"], importerPublishes: true },
  "declaration-ordered.star": { signatureNames: ["MissingField", "Broken"], callables: ["after"], importerPublishes: false },
  "declaration-no-reexport.star": { signatureNames: ["Collision"], callables: ["after"], importerPublishes: false },
  "declaration-cross-kind.star": { signatureNames: ["first", "Token"], callables: [], importerPublishes: false },
  "resource-recovery.star": { signatureNames: ["Counter"], callables: ["before", "after"], importerPublishes: true },
  "resource-hidden-constructor.star": { signatureNames: ["Counter"], callables: ["before", "after"], importerPublishes: false },
} as const;
type DeclarationCase = keyof typeof declarationCases;
const declaration = Object.hasOwn(declarationCases, inputs.entry_path);
const native = Bun.argv[2] === "--native";
const main = inputs.entry_path;
let diagnostics: unknown[];

function runNative(mode: string) {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, mode], { stdin: Buffer.from(request) });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return JSON.parse(result.stdout.toString());
}

if (native && main.startsWith("resource-")) {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE ?? join(import.meta.dir, ".native-check-oracle");
  diagnostics = await withWorkspaceFixture(inputs, (root, entry) => {
    const result = Bun.spawnSync([oracle, entry, root]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    return JSON.parse(result.stdout.toString()).diagnostics;
  });
} else if (native) {
  const acceptance = runNative("--graph-check");
  if (acceptance.end === "final") {
    assert.equal(main, "mixed-valid.star");
    diagnostics = [];
  } else if (declaration) {
    const reports = runNative("--disclosure-warning-diagnostics").reports as {
      facet: string; phase: string; diagnostics: { module: string; code: string; kind: string }[];
    }[];
    const graph = reports.find(report => report.facet === "graph");
    assert.equal(graph?.phase, "type-rejected");
    diagnostics = graph.diagnostics.map(({ module, code, kind }) => ({ module, code, kind }));
  } else {
    diagnostics = runNative("--module-checker-facts").cells.diagnostics;
  }
} else {
  const checked = checkGraph(await loadFixtureGraph(inputs), moduleDiagnosticBindings());
  const observed = checked.cells.module_diagnostics as Diagnostic[];
  if (main === "mixed-valid.star") {
    assert.equal(checked.class, "finished");
    assert.equal(checked.cells.outcome, "completed");
    assert.deepEqual(observed, []);
    diagnostics = [];
  } else {
    assert.equal(checked.class, "refused");
    assert.equal(checked.cells.outcome, "rejected");
    assert.deepEqual(checked.cells.typed_module_graph, { Modules: { entries: [], modules: [] } });
    assert.deepEqual(checked.cells.module_diagnostic, observed[0]);
    if (declaration) {
      const expected = declarationCases[main as DeclarationCase];
      type Export = { Exports: { callables: string[] } };
      const exports = checked.cells.module_declarations as Record<string, Export>;
      assert.deepEqual(exports[main === "declaration-cross-kind.star" ? main : "helper.star"].Exports.callables,
        expected.callables);
      const modules = checked.cells.modules as { Module?: { id: string }; Linked?: { id: string } }[];
      const provisionals = modules.map(node => (node.Module ?? node.Linked)?.id);
      assert.equal(provisionals.includes(main), expected.importerPublishes);
      assert.ok(!provisionals.includes("helper.star"));
      const signatures = observed.flatMap(item => "Signature" in item ? [item.Signature.name] : []);
      assert.deepEqual(signatures, expected.signatureNames);
      const signatureCodes: Record<string, string> = {
        "unknown-parameter-type": "E0011",
        "type-already-defined": "E0012",
        "reserved-abi-name": "E0055",
      };
      diagnostics = observed.map(item => {
        if ("Signature" in item) {
          const { module, reason } = item.Signature;
          const code = signatureCodes[reason];
          assert.ok(code, reason);
          return { module, code, kind: "error" };
        }
        if ("Body" in item) {
          assert.equal(item.Body.reason, "unknown-constructor");
          return { module: item.Body.module, code: "E0001", kind: "error" };
        }
        assert.ok(item.Import.issue.UnknownImportName);
        return { module: item.Import.module, code: "E0037", kind: "error" };
      });
    } else {
      assert.equal(observed.length, 1);
      const [item] = observed;
      assert.ok("Import" in item);
      const { module, issue } = item.Import;
      if (main === "wit-missing-first.star") {
        assert.deepEqual(issue, { UnknownWitImportName: { name: "missingWit" } });
        assert.equal(checked.cells.reason, "unknown-import-function");
        diagnostics = [{ Import: { module, issue: { UnknownImportName: issue.UnknownWitImportName } } }];
      } else {
        diagnostics = observed;
      }
    }
  }
}
const diagnostic = JSON.stringify(diagnostics, (_key, value) =>
  typeof value === "object" && value !== null && !Array.isArray(value)
    ? Object.fromEntries(Object.entries(value).sort(([a], [b]) => a.localeCompare(b)))
    : value);
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
