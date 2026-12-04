import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type TypeKey = { Type?: { name: string }; Namespace?: { name: string } } | { $string: string } | string;
type TypeBinding = { Bound?: { place: unknown; ty: unknown; mutable: boolean } };
type Namespace = { Namespace?: { exports: BindingMap } };
type BindingMap = [TypeKey, TypeBinding & Namespace][];
type Published = { Exports: { bindings: BindingMap } };
type Parameter = { Value?: { name: string; slot: number; ty: unknown } };
type Body = { LetValue?: { name: string; ty: unknown; value: { Record?: { fields: unknown[]; ty: unknown } }; next: Body } };
type Definition = { Helper?: { name: string; parameters: Parameter[] }; Script?: { name: string; body: Body } };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: { entries: string[]; modules: { Module?: Module; Linked?: Module }[] } };

const oracleHash = "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754";
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace, true);
assert.equal(inputs.entry_path, "entry.star");
assert.deepEqual(inputs.fixture_paths, ["provider.star"]);
assert.equal(inputs.fixture_sources.length, 1);
for (const [path, source] of [[inputs.entry_path, inputs.source], ["provider.star", inputs.fixture_sources[0]]] as const) {
  assert.deepEqual(Buffer.from(source.$hex, "hex"), Buffer.from(await Bun.file(join(import.meta.dir, "fixtures", path)).bytes()));
}

const recordShape = { Record: { fields: [{ Named: { name: "value", ty: "I64" } }, { Named: { name: "flag", ty: "Bool" } }] } };

function lookup(bindings: BindingMap, key: "Type" | "Namespace", name: string) {
  const rows = bindings.filter(([candidate]) => typeof candidate === "object" && key in candidate
    && (candidate as { Type?: { name: string }; Namespace?: { name: string } })[key]?.name === name);
  assert.equal(rows.length, 1, `Expected one ${key} binding for ${name}`);
  return rows[0][1];
}

function observedDeclaration(bindings: BindingMap, key: string, providerName: string) {
  const { Bound: bound } = lookup(bindings, "Type", key);
  assert.ok(bound);
  assert.deepEqual(bound.place, { RecordDeclaration: { name: providerName } });
  assert.deepEqual(bound.ty, { NamedRecord: { name: providerName, fields: recordShape.Record.fields } });
  return { key, place: bound.place };
}

function checked(root: string, entry: string) {
  const result = checkGraph(loadModuleGraph(entry, root));
  assert.equal(result.class, "finished", result.reason);
  assert.equal(result.cells.outcome, "completed");
  assert.equal(result.cells.module_id, "entry.star");
  assert.deepEqual(result.cells.module_diagnostics, []);

  const scope = result.cells.callable_bindings as BindingMap;
  const exports = result.cells.module_declarations as Record<string, Published>;
  const provider = exports["provider.star"].Exports.bindings;
  const local = exports["entry.star"].Exports.bindings;
  const namespace = lookup(scope, "Namespace", "Definitions").Namespace;
  assert.ok(namespace);
  const declarations = {
    providerExport: observedDeclaration(provider, "Point", "Point"),
    localExport: observedDeclaration(local, "Local", "Local"),
    localScope: observedDeclaration(scope, "Local", "Local"),
    namedImport: observedDeclaration(scope, "Position", "Point"),
    namespaceImport: observedDeclaration(namespace.exports, "Point", "Point"),
  };

  const graph = result.cells.typed_module_graph as CheckedGraph;
  assert.deepEqual(graph.Modules.entries, ["entry.star"]);
  const selected = graph.Modules.modules.map(({ Module, Linked }) => Module ?? Linked).find(module => module?.id === "entry.star");
  assert.ok(selected);
  const definitions = selected.program.Definitions.definitions;
  const parameters = ["local_value", "alias_value", "qualified_value"].map(name => {
    const helper = definitions.find(definition => definition.Helper?.name === name)?.Helper;
    assert.ok(helper);
    assert.deepEqual(helper.parameters, [{ Value: { name: "input", slot: 0, ty: recordShape } }]);
    return { helper: name, ty: helper.parameters[0].Value?.ty };
  });
  const run = definitions.find(definition => definition.Script?.name === "run")?.Script;
  assert.ok(run);
  let body = run.body;
  const constructors = [["local", 3, false], ["alias", 7, true], ["qualified", 11, false]].map(([name, value, flag]) => {
    const binding = body.LetValue;
    assert.ok(binding, `Expected checked binding ${name}`);
    const record = binding.value.Record;
    assert.equal(binding.name, name);
    assert.deepEqual(binding.ty, recordShape);
    assert.ok(record);
    assert.deepEqual(record.ty, recordShape);
    assert.deepEqual(record.fields, [{ Integer: { ty: "I64", value } }, { Boolean: { value: flag } }]);
    body = binding.next;
    return { name, record };
  });
  return { declarations, parameters, constructors };
}

async function native(root: string, entry: string) {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen completion census checker");
  const hash = new Bun.CryptoHasher("sha256").update(await Bun.file(oracle).arrayBuffer()).digest("hex");
  assert.equal(hash, oracleHash);
  const actual = Bun.spawnSync([oracle, entry, root]);
  assert.equal(actual.exitCode, 0, actual.stderr.toString());
  const { diagnostics } = JSON.parse(actual.stdout.toString()) as { diagnostics: unknown[] };
  assert.deepEqual(diagnostics, []);
  return { diagnostics };
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const reading = await withWorkspaceFixture(inputs, mode === "--native" ? native : checked);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(reading) }, readings: [] }));
