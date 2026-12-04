import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";
import type { Diagnostic } from "../../enum-payload-record-bindings/fixture";

type SourceReceipt = { file: string; sourceSha256: string };
type CaseReceipt = SourceReceipt & { name: string; symbol: string; origin: string; diagnostics: Diagnostic[] };
type Declaration = { Declared: { module: string; kind: string; name: string } };
type CallTarget = { Local: { declaration: Declaration } };
type VariantPayload =
  | { Tuple: { members: { More: { head: { NamedRecord: { name: string } } } } } }
  | { Record: { fields: { Record: { label: string; name: string } }[] } };
type SourceEnum = {
  owner: Declaration;
  layout: unknown;
  variants: { Case: { name: string; payload: VariantPayload } }[];
};
type Callable = {
  place: { Function: { callee: CallTarget; parameters: unknown[] } };
  ty: { DeclaredEnum: SourceEnum };
};
type Binding = { Bound?: Callable; Namespace?: { exports: Bindings } };
type Bindings = [string | { $string?: string; Namespace?: { name: string } }, Binding][];
type CheckedImport = { Binding: { local: string; target: CallTarget; parameters: unknown[]; result: unknown } };
type CheckedDiagnostic =
  | { Body: { module: string; reason: string } }
  | { Import: { module: string; issue: { Other: { reason: string } } } }
  | { At: { diagnostic: CheckedDiagnostic } };

const receipt = await Bun.file(join(import.meta.dir, "NATIVE-RECEIPT.json")).json() as {
  pin: string;
  oracleSha256: string;
  provider: SourceReceipt;
  cases: CaseReceipt[];
};
assert.equal(receipt.pin, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace, true);
assert.deepEqual(inputs.fixture_paths, [receipt.provider.file]);
assert.equal(inputs.fixture_sources.length, 1);
const exact = receipt.cases.find(({ file }) => file === inputs.entry_path);
assert.ok(exact, "Register the exact entry in the pinned native receipt");
for (const [recorded, supplied] of [[exact, inputs.source], [receipt.provider, inputs.fixture_sources[0]]] as const) {
  const bytes = Buffer.from(supplied.$hex, "hex");
  assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), recorded.sourceSha256);
  assert.deepEqual(bytes, Buffer.from(await Bun.file(join(import.meta.dir, "fixtures", recorded.file)).bytes()));
}

const nativeCode = new Map([
  ["refutable-let-pattern", "E0057"],
  ["missing-record-field", "E0020"],
  ["unknown-imported-declaration", "E0037"],
]);

function lookupCallable(bindings: Bindings, name: string) {
  return bindings.find(([key]) => typeof key === "string" ? key === name : key.$string === name)?.[1].Bound;
}

function verifyDeclaredResult(cells: Record<string, unknown>, fixture: CaseReceipt) {
  const module = receipt.provider.file;
  const exported = cells.module_declarations as Record<string, { Exports: { bindings: Bindings } }>;
  const published = lookupCallable(exported[module].Exports.bindings, fixture.symbol);
  assert.ok(published);
  const scope = cells.callable_bindings as Bindings;
  const namespaceImport = fixture.name.startsWith("namespace-");
  const namespace = scope.find(([key]) => typeof key === "object" && key.Namespace?.name === "Definitions")?.[1].Namespace;
  const selected = namespaceImport ? namespace && lookupCallable(namespace.exports, fixture.symbol) : lookupCallable(scope, "read");
  assert.ok(selected);
  assert.deepEqual(selected.ty, published.ty);
  const target = { Local: { declaration: { Declared: { module, kind: "Helper", name: fixture.symbol } } } };
  assert.deepEqual(selected.place.Function, { callee: target, parameters: [] });
  const declared = selected.ty.DeclaredEnum;
  assert.deepEqual(declared.owner, { Declared: { module, kind: "Enum", name: fixture.origin } });
  assert.equal(declared.variants.length, 1);
  const { name, payload } = declared.variants[0].Case;
  assert.equal(name, "Item");
  if ("Tuple" in payload) {
    assert.equal(payload.Tuple.members.More.head.NamedRecord.name, "Point");
  } else {
    assert.equal(payload.Record.fields.length, 1);
    const { label, name } = payload.Record.fields[0].Record;
    assert.deepEqual({ label, name }, { label: "item", name: "Point" });
  }
  const local = namespaceImport ? `Definitions::${fixture.symbol}` : "read";
  const imports = cells.resolved_imports as CheckedImport[];
  const selectedImports = imports.filter(({ Binding }) => Binding.local === local);
  assert.equal(selectedImports.length, 1);
  const { target: actualTarget, parameters, result } = selectedImports[0].Binding;
  assert.deepEqual({ target: actualTarget, parameters, result }, { target, parameters: [], result: declared.layout });
}

function project(value: CheckedDiagnostic): Diagnostic {
  if ("At" in value) return project(value.At.diagnostic);
  if ("Import" in value) {
    const { module, issue } = value.Import;
    assert.ok("Other" in issue, JSON.stringify(issue));
    const { reason } = issue.Other;
    return { module, code: nativeCode.get(reason) ?? reason, kind: "error" };
  }
  assert.ok("Body" in value, JSON.stringify(value));
  const { module, reason } = value.Body;
  return { module, code: nativeCode.get(reason) ?? reason, kind: "error" };
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const diagnostics = await withWorkspaceFixture(inputs, async (root, entry) => {
  if (mode === "--native") {
    const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
    assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen completion checker");
    assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"), receipt.oracleSha256);
    const result = Bun.spawnSync([oracle, entry, root]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    const { diagnostics } = JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] };
    assert.deepEqual(diagnostics, exact.diagnostics);
    return diagnostics;
  }

  const checked = checkGraph(loadModuleGraph(entry, root));
  const diagnostics = (checked.cells.module_diagnostics as CheckedDiagnostic[]).map(project);
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    assert.ok(checked.cells.typed_module_graph);
    assert.deepEqual(diagnostics, []);
  } else {
    assert.equal(checked.class, "refused", checked.reason);
    if (checked.cells.outcome === "unsupported") {
      return [...diagnostics, { module: inputs.entry_path, code: checked.reason, kind: "unsupported" }];
    }
    assert.equal(checked.cells.outcome, "rejected", checked.reason);
    assert.ok(diagnostics.length, checked.reason);
  }
  verifyDeclaredResult(checked.cells, exact);
  return diagnostics;
});

console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind])),
}, readings: [] }));
