import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type Key = string | { $string?: string; Namespace?: { name: string } };
type Callable = { Bound?: { place: { Function: { callee: unknown; parameters: unknown[] } }; ty: unknown } };
type Binding = Callable & { Namespace?: { exports: BindingMap } };
type BindingMap = [Key, Binding][];
type Published = { Exports: { bindings: BindingMap } };
type CheckedImport = { Binding: { local: string; target: unknown; parameters: unknown[]; result: unknown } };
type Diagnostic = { module: string; code: string; kind: string };

const provider = "provider.star";
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^(named|namespace)-(provider|other)\.star$/);
assert.equal(inputs.workspace, true);
assert.deepEqual(inputs.fixture_paths, [provider]);
assert.equal(inputs.fixture_sources.length, 1);
for (const [file, input] of [[inputs.entry_path, inputs.source], [provider, inputs.fixture_sources[0]]] as const) {
  const bytes = await Bun.file(join(import.meta.dir, "fixtures", file)).bytes();
  assert.deepEqual(Buffer.from(input.$hex, "hex"), Buffer.from(bytes));
}

const fields = [{ Named: { name: "value", ty: "I64" } }, { Named: { name: "flag", ty: "Bool" } }];
const target = { Local: { declaration: { Declared: { module: provider, kind: "Helper", name: "produce" } } } };
function functionBinding(bindings: BindingMap, name: string) {
  const rows = bindings.filter(([key]) => typeof key === "string" ? key === name : key.$string === name);
  assert.equal(rows.length, 1, `Expected one callable binding for ${name}`);
  const { Bound: bound } = rows[0][1];
  assert.ok(bound);
  assert.deepEqual(bound.place.Function, { callee: target, parameters: [] });
  assert.deepEqual(bound.ty, { NamedRecord: { name: "Point", fields } });
  return bound;
}

function checkedWitness(cells: Record<string, unknown>) {
  assert.equal(cells.module_id, inputs.entry_path);
  const scope = cells.callable_bindings as BindingMap;
  const exports = cells.module_declarations as Record<string, Published>;
  const published = functionBinding(exports[provider].Exports.bindings, "produce");
  const named = inputs.entry_path.startsWith("named-");
  let selected;
  if (named) {
    selected = functionBinding(scope, "read");
  } else {
    const namespace = scope.find(([key]) => typeof key === "object" && key.Namespace?.name === "Definitions")?.[1].Namespace;
    assert.ok(namespace);
    selected = functionBinding(namespace.exports, "produce");
  }

  const local = named ? "read" : "Definitions::produce";
  const imports = cells.resolved_imports as CheckedImport[];
  const matching = imports.filter(({ Binding }) => Binding.local === local);
  assert.equal(matching.length, 1);
  const { result, target: importedTarget, parameters } = matching[0].Binding;
  assert.deepEqual({ target: importedTarget, parameters, result }, { target, parameters: [], result: { Record: { fields } } });
  return { published: published.ty, selected: selected.ty, checkedImport: { local, target: importedTarget, parameters, result } };
}

function krs(root: string, entry: string) {
  const checked = checkGraph(loadModuleGraph(entry, root));
  assert.ok(checked.class === "finished" || checked.class === "refused", checked.reason);
  const witness = checkedWitness(checked.cells);
  const raw = checked.cells.module_diagnostics as { Body: { module: string; reason: string } }[];
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    const graph = checked.cells.typed_module_graph as {
      Modules: { entries: string[]; modules: { Linked?: { id: string; bindings: CheckedImport[] } }[] };
    };
    assert.deepEqual(graph.Modules.entries, [inputs.entry_path]);
    const selected = graph.Modules.modules.find(({ Linked }) => Linked?.id === inputs.entry_path)?.Linked;
    assert.ok(selected);
    const published = selected.bindings.filter(({ Binding }) => Binding.local === witness.checkedImport.local);
    assert.equal(published.length, 1);
    const { local, target, parameters, result } = published[0].Binding;
    assert.deepEqual({ local, target, parameters, result }, witness.checkedImport);
    assert.deepEqual(raw, []);
  } else {
    assert.equal(checked.cells.outcome, "rejected");
    assert.ok(raw.length);
  }
  const diagnostics: Diagnostic[] = raw.map(({ Body }) => {
    assert.equal(Body.reason, "non-exhaustive-match");
    return { module: Body.module, code: "E0027", kind: "error" };
  });
  return { diagnostics, witness };
}

async function native(root: string, entry: string) {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen completion census checker");
  assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"),
    "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754");
  const actual = Bun.spawnSync([oracle, entry, root]);
  assert.equal(actual.exitCode, 0, actual.stderr.toString());
  return JSON.parse(actual.stdout.toString()) as { diagnostics: Diagnostic[] };
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs" || mode === "--witness");
if (mode === "--witness") {
  const { witness } = await withWorkspaceFixture(inputs, krs);
  console.log(JSON.stringify(witness));
} else {
  const { diagnostics } = await withWorkspaceFixture(inputs, mode === "--native" ? native : krs);
  console.log(JSON.stringify({ end: "final", cells: {
    diagnostic: JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind])),
  }, readings: [] }));
}
