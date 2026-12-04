import assert from "node:assert/strict";
import { join } from "node:path";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { checkGraph } from "../../run";

type Diagnostic = { module: string; code: string; kind: string };
type CheckerDiagnostic = { Body: { module: string; reason: string } } | { At: { diagnostic: CheckerDiagnostic } };
type CheckedRecord = { fields: unknown };
type RecordReference = CheckedRecord & { name: string };
type ResultReference = {
  scheme: string;
  arguments: { More: { rest: { More: { head: { NamedRecord: RecordReference } } } } };
};
type Reference = { PreludeEnum?: ResultReference; NamedRecord?: RecordReference };
type ValueType = {
  Record?: CheckedRecord;
  Enum?: { representation: string; variants: {
    Case: { name: string; payload: { Tuple: { members: { More: { head: ValueType } } } } };
  }[] };
};
type Key = string | { $string?: string; Namespace?: { name: string } };
type Binding = { Bound?: { ty: Reference }; Namespace?: { exports: Bindings } };
type Bindings = [Key, Binding][];
type GraphCells = {
  callable_bindings: Bindings;
  module_declarations: Record<string, { Exports: { bindings: Bindings } }>;
  resolved_imports: { Binding?: { local: string; result: ValueType } }[];
  typed_module_graph: { Modules: { modules: { Module?: CheckedModule; Linked?: CheckedModule }[] } };
};
type CheckedModule = {
  id: string;
  program: { Definitions: { definitions: { Helper?: { name: string; result: ValueType; body: unknown } }[] } };
};

const innerFields = [{ Named: { name: "value", ty: "I64" } }];
const codes = new Map([["call-argument-type", "E0031"], ["non-exhaustive-match", "E0027"]]);

function diagnostic(value: CheckerDiagnostic): Diagnostic {
  if ("At" in value) return diagnostic(value.At.diagnostic);
  const { module, reason } = value.Body;
  const code = codes.get(reason);
  assert.ok(code, `Unexpected KRS diagnostic ${reason}`);
  return { module, code, kind: "error" };
}

function resultReference(bindings: Bindings, name: string) {
  const binding = bindings.find(([key]) => (typeof key === "string" ? key : key.$string) === name)?.[1].Bound;
  assert.ok(binding, `Missing checked callable ${name}`);
  return binding.ty;
}

function checkResultLayout(layout: ValueType) {
  assert.equal(layout.Enum?.representation, "Result");
  const err = layout.Enum?.variants.find(({ Case }) => Case.name === "Err");
  assert.deepEqual(err?.Case.payload.Tuple.members.More.head.Record?.fields, innerFields);
}

function checkPublication(cells: GraphCells, entry: string, imported: boolean) {
  const namespace = entry === "namespace-qualified-prelude-helper.star";
  const nonPrelude = entry === "non-prelude-named-record-helper.star";
  const helper = nonPrelude ? "plain" : entry === "nullary-prelude-helper.star" ? "produce" : "identity";
  const namespaceBinding = cells.callable_bindings.find(([key]) =>
    typeof key !== "string" && key.Namespace?.name === "Provider")?.[1].Namespace;
  if (namespace) assert.ok(namespaceBinding);
  const reference = resultReference(namespaceBinding?.exports ?? cells.callable_bindings, helper);
  const symbol = namespace ? `Provider::${helper}` : helper;
  const dependency = "provider.star";
  if (imported) {
    assert.deepEqual(reference, resultReference(cells.module_declarations[dependency].Exports.bindings, helper));
    const layout = cells.resolved_imports.find(({ Binding }) => Binding?.local === symbol)?.Binding?.result;
    assert.ok(layout, `Missing published import ${symbol}`);
    if (nonPrelude) assert.deepEqual(layout.Record?.fields, innerFields);
    else checkResultLayout(layout);
  }
  if (nonPrelude) {
    assert.deepEqual(reference.NamedRecord, { name: "Inner", fields: innerFields });
    return;
  }
  assert.equal(reference.PreludeEnum?.scheme, "Result");
  assert.deepEqual(reference.PreludeEnum?.arguments.More.rest.More.head.NamedRecord, { name: "Inner", fields: innerFields });
  const provider = cells.typed_module_graph.Modules.modules.map(({ Module, Linked }) => Module ?? Linked)
    .find((module) => module?.id === (imported ? dependency : entry));
  const checkedHelper = provider?.program.Definitions.definitions.find(({ Helper }) => Helper?.name === helper)?.Helper;
  assert.ok(checkedHelper?.body);
  checkResultLayout(checkedHelper.result);
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^[a-z-]+\.star$/);
assert.deepEqual(inputs.fixture_paths, inputs.workspace ? ["provider.star"] : []);
assert.equal(inputs.fixture_paths.length, inputs.fixture_sources.length);
for (const [file, bytes] of [[inputs.entry_path, inputs.source] as const,
  ...inputs.fixture_paths.map((path, index) => [path, inputs.fixture_sources[index]] as const)]) {
  assert.deepEqual(Buffer.from(bytes.$hex, "hex"), Buffer.from(await Bun.file(join(import.meta.dir, "fixtures", file)).bytes()));
}

function krs(root: string, entry: string): Diagnostic[] {
  const checked = checkGraph(loadModuleGraph(entry, root));
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    assert.deepEqual(checked.cells.module_diagnostics, []);
    checkPublication(checked.cells as GraphCells, inputs.entry_path, inputs.workspace);
    return [];
  }
  assert.equal(checked.class, "refused", checked.reason);
  const diagnostics = checked.cells.module_diagnostics as CheckerDiagnostic[];
  assert.ok(diagnostics.length, `No checked diagnostics for ${checked.reason}`);
  return diagnostics.map(diagnostic);
}

async function native(root: string, entry: string): Promise<Diagnostic[]> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen module checker");
  assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"),
    "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754");
  const result = Bun.spawnSync([oracle, entry, root]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] }).diagnostics;
}

const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");
const diagnostics = await withWorkspaceFixture(inputs, mode === "--native" ? native : krs);
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind])),
}, readings: [] }));
