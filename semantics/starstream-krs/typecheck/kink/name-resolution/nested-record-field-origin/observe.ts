import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: WorkspaceFixture;
};
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^[a-z-]+\.star$/);
const fixture = await Bun.file(join(import.meta.dir, "fixtures", inputs.entry_path)).bytes();
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(fixture));

type Diagnostic = { module: string; code: string; kind: string };
const codes = new Map([
  ["unknown-record-constructor", "E0016"],
  ["unknown-namespace", "E0017"],
  ["unknown-record-field", "E0018"],
  ["duplicate-record-field", "E0019"],
  ["missing-record-field", "E0020"],
  ["match-arm-type-mismatch", "E0008"],
  ["non-exhaustive-match", "E0027"],
  ["unreachable-pattern", "E0028"],
  ["refutable-let-pattern", "E0057"],
  ["assignment-mismatch", "E0003"],
  ["unbound-name", "E0001"],
  ["duplicate-local", "E0002"],
  ["enum-payload-mismatch", "E0024"],
  ["type-mismatch", "E0008"],
  ["pattern-literal-type-mismatch", "E0008"],
  ["enum-scrutinee-mismatch", "E0025"],
  ["literal-out-of-range", "E0044"],
  ["tuple-pattern-shape", "E0056"],
  ["let-else-fallthrough", "E0058"],
]);

const layout = {
  Record: { fields: [
    { Named: { name: "inner", ty: { Record: { fields: [
      { Named: { name: "control", ty: "Bool" } },
      { Named: { name: "item", ty: { Record: { fields: [
        { Named: { name: "flag", ty: "Bool" } },
        { Named: { name: "value", ty: "I64" } },
      ] } } } },
    ] } } } },
    { Named: { name: "ordinal", ty: "I64" } },
  ] },
};
const innerLayout = layout.Record.fields[0].Named.ty;
const itemLayout = innerLayout.Record.fields[1].Named.ty;
const outerReference = {
  NamedRecord: { name: "Outer", fields: [
    { Record: { label: "inner", name: "Holder", fields: [
      { Named: { name: "control", ty: "Bool" } },
      { Record: { label: "item", name: "Inner", fields: itemLayout.Record.fields } },
    ] } },
    { Named: { name: "ordinal", ty: "I64" } },
  ] },
};
type Scope = [{ Type?: { name: string } }, { Bound?: { ty: unknown } }][];
type ProjectedField = { receiver: { RecordField?: ProjectedField; ValueArgument?: { ty: unknown } }; index: number; ty: unknown };
function recordFields(node: unknown): ProjectedField[] {
  if (typeof node !== "object" || node === null) return [];
  return [
    ...("RecordField" in node ? [node.RecordField as ProjectedField] : []),
    ...Object.values(node).flatMap(recordFields),
  ];
}
function checkFieldOrigin(cells: Record<string, unknown>) {
  assert.equal(cells.module_id, inputs.entry_path);
  const key = inputs.entry_path.startsWith("imported-") ? "Subject" : "Outer";
  const binding = (cells.callable_bindings as Scope).find(([name]) => name.Type?.name === key)?.[1].Bound;
  assert.ok(binding);
  assert.deepEqual(binding.ty, outerReference);

  if (cells.outcome === "completed") {
    const graph = cells.typed_module_graph as {
      Modules: { modules: { Module?: { id: string; program: unknown }; Linked?: { id: string; program: unknown } }[] };
    };
    const selected = graph.Modules.modules.map(({ Module, Linked }) => Module ?? Linked).find(module => module?.id === inputs.entry_path);
    assert.ok(selected);
    const projectedItem = recordFields(selected.program).find(field =>
      field.index === 1 && field.receiver.RecordField?.index === 0 && field.receiver.RecordField.receiver.ValueArgument);
    assert.ok(projectedItem);
    assert.deepEqual(projectedItem.ty, itemLayout);
    assert.deepEqual(projectedItem.receiver.RecordField?.ty, innerLayout);
    assert.deepEqual(projectedItem.receiver.RecordField?.receiver.ValueArgument?.ty, layout);
  }
}

function krs(root: string, entry: string): Diagnostic[] {
  const checked = checkGraph(loadModuleGraph(entry, root));
  checkFieldOrigin(checked.cells);
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    assert.ok(checked.cells.typed_module_graph);
    assert.deepEqual(checked.cells.module_diagnostics, []);
    return [];
  }
  assert.equal(checked.class, "refused", checked.reason);
  const diagnostics = checked.cells.module_diagnostics as { Body: { module: string; reason: string } }[];
  assert.ok(diagnostics.length, `No checked diagnostics for ${checked.reason}`);
  return diagnostics.map(({ Body }) => {
    const code = codes.get(Body.reason);
    assert.ok(code, `Unexpected KRS diagnostic ${Body.reason}`);
    return { code, kind: "error", module: Body.module };
  });
}

async function native(root: string, entry: string): Promise<Diagnostic[]> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen 583a module checker");
  const sha = new Bun.CryptoHasher("sha256").update(await Bun.file(oracle).arrayBuffer()).digest("hex");
  assert.equal(sha, "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754");
  const result = Bun.spawnSync([oracle, entry, root]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] }).diagnostics;
}

const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");
assert.equal(inputs.fixture_paths.length, inputs.fixture_sources.length);
for (const [index, path] of inputs.fixture_paths.entries()) {
  assert.ok(path === "provider.star" || path === "point.star");
  const bytes = await Bun.file(join(import.meta.dir, "fixtures", path)).bytes();
  assert.deepEqual(Buffer.from(inputs.fixture_sources[index].$hex, "hex"), Buffer.from(bytes));
}
const diagnostics = await withWorkspaceFixture(inputs, mode === "--native" ? native : krs);
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind])),
}, readings: [] }));
