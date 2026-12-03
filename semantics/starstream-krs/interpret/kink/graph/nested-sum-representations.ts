import assert from "node:assert/strict";
import { invokeExport } from "../../run";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { checkedScripts, type ValueType } from "../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { checkGraph } from "../../../typecheck/run";
import { sourcePath } from "../../../typecheck/kink/nested-sum-representations/fixture";

const id = "nested-cross-representation";
const entry = id + ".star";
const [, , checkedEndPath, ...extra] = Bun.argv;
assert.equal(extra.length, 0, "Usage: bun nested-sum-representations.ts [checked-end.json]");
const checked = (checkedEndPath
  ? await Bun.file(checkedEndPath).json()
  : checkGraph(loadModuleGraph(sourcePath(id)))) as Parameters<typeof checkedScripts>[0];

const [script, ...otherScripts] = checkedScripts(checked);
assert.ok(script?.name === "convert" && otherScripts.length === 0);
assert.deepEqual(checked.cells.typed_module_graph?.Modules.entries, [entry]);
const [parameter] = script.parameters;
assert.ok("Value" in parameter);

function nestedSums(type: ValueType) {
  assert.ok(typeof type === "object" && "Record" in type);
  const [field, ...otherFields] = type.Record.fields;
  assert.ok(field?.Named.name === "contents" && otherFields.length === 0);
  const tuple = field.Named.ty;
  assert.ok(typeof tuple === "object" && "Tuple" in tuple);
  const members = tuple.Tuple.members;
  assert.ok(members !== "End" && members.More.rest !== "End");
  const [first, second] = [members.More.head, members.More.rest.More.head];
  assert.equal(members.More.rest.More.rest, "End");
  assert.ok(typeof first === "object" && "Enum" in first);
  assert.ok(typeof second === "object" && "Enum" in second);
  return [first.Enum, second.Enum];
}

const inputTypes = nestedSums(parameter.Value.ty);
const resultTypes = nestedSums(script.result);
assert.deepEqual(inputTypes.map(type => type.representation), ["Option", "Result"]);
assert.deepEqual(resultTypes.map(type => type.representation), ["Variant", "Variant"]);
assert.deepEqual(inputTypes.map(type => type.variants), resultTypes.map(type => type.variants));

const variant = (index: number, fields: (number | boolean)[]) => ({ Variant: { index, fields } });
for (const [id, left, right] of [
  ["some-err", variant(1, [23]), variant(1, [false])],
  ["none-ok", variant(0, []), variant(0, [31])],
] as const) {
  const value = { Record: { fields: [{ Tuple: { members: [left, right] } }] } };
  const end = invokeExport(checked.cells.typed_module_graph,
    { contract: entry, name: script.name, arguments: [value] });
  assert.equal(end.class, "finished", end.reason);
  assert.equal(end.cells.outcome, "completed");
  assert.deepEqual(end.cells.guest_outcome, { Returned: { ty: script.result, value, resources: {} } });
  console.log(JSON.stringify({ id, guest_outcome: end.cells.guest_outcome }));
}
