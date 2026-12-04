import assert from "node:assert/strict";
import { join } from "node:path";
import { elaborateGraph } from "../../../typecheck/run";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { interpretProgram } from "../../run";
import { oraclePath, provenance } from "../disclosure-execution/provenance";

type ValueType = "Bool" | "I64" | RecordType | { Tuple: { members: Members } };
type RecordField = { Named: { name: string; ty: ValueType } };
type RecordType = { Record: { fields: RecordField[] } };
type Members = "End" | { More: { head: ValueType; rest: Members } };

const inner: RecordType = { Record: { fields: [
  { Named: { name: "flag", ty: "Bool" } },
  { Named: { name: "value", ty: "I64" } },
] } };
const pair: ValueType = { Tuple: { members: { More: {
  head: inner, rest: { More: { head: inner, rest: "End" } },
} } } };

const cases = {
  "tuple-named-records.star": {
    subject: { Record: { fields: [{ Named: { name: "pair", ty: pair } }] } },
    projections: ["field:0", "field:0/tuple:0", "field:0/tuple:0/field:0", "field:0/tuple:0/field:1",
      "field:0/tuple:1", "field:0/tuple:1/field:1"],
  },
  "direct-nested-record.star": {
    subject: { Record: { fields: [
      { Named: { name: "control", ty: "Bool" } },
      { Named: { name: "item", ty: inner } },
    ] } },
    projections: ["field:1", "field:1/field:0", "field:1/field:1"],
  },
} as const;
const label = "Observe";

type Input = WorkspaceFixture & { entry_path: keyof typeof cases; test_name: string };
type Definition = string | {
  Test?: { description: { Named?: { value: string } } };
  Helper?: { name: string; body: unknown };
};
type CheckedGraph = { Modules: { modules: { Module: { id: string; program: { Definitions: { definitions: Definition[] } } } }[] } };
type Trace = { application_events: { Emit: {
  declaration: { AbiEvent: { module: string; abi: string; name: string } }; values: unknown[];
} }[] };
type Projection =
  | { RecordField: { receiver: Projection; index: number; ty: ValueType } }
  | { TupleElement: { tuple: Projection; index: number; ty: ValueType } }
  | { ValueLocal: { ty: ValueType } }
  | { ValueArgument: { ty: ValueType } };

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
assert.equal(protocol, "kink-implementation/6");
assert.ok(Object.hasOwn(cases, inputs.entry_path));
assert.equal(inputs.test_name, label);
assert.equal(inputs.workspace, false);
assert.deepEqual(inputs.fixture_paths, []);
assert.deepEqual(inputs.fixture_sources, []);
const fixture = cases[inputs.entry_path];
const source = await Bun.file(join(import.meta.dir, "fixtures", inputs.entry_path)).bytes();
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(source));

function memberAt(members: Members, index: number): ValueType {
  assert.ok(members !== "End", "Checked tuple projection index is out of range");
  if (index === 0) return members.More.head;
  return memberAt(members.More.rest, index - 1);
}

function pathOf(term: Projection): { path: string[]; type: ValueType } {
  if ("RecordField" in term) {
    const { receiver, index, ty } = term.RecordField;
    const parent = pathOf(receiver);
    assert.ok(typeof parent.type === "object" && "Record" in parent.type);
    assert.deepEqual(ty, parent.type.Record.fields[index].Named.ty);
    return { path: [...parent.path, `field:${index}`], type: ty };
  }
  if ("TupleElement" in term) {
    const { tuple, index, ty } = term.TupleElement;
    const parent = pathOf(tuple);
    assert.ok(typeof parent.type === "object" && "Tuple" in parent.type);
    assert.deepEqual(ty, memberAt(parent.type.Tuple.members, index));
    return { path: [...parent.path, `tuple:${index}`], type: ty };
  }
  const subject = "ValueLocal" in term ? term.ValueLocal : term.ValueArgument;
  assert.ok(subject, "Checked projection must start at a structural match subject");
  assert.deepEqual(subject.ty, fixture.subject);
  return { path: [], type: subject.ty };
}

function pathsIn(node: unknown): string[] {
  if (typeof node !== "object" || node === null) return [];
  const paths = Object.values(node).flatMap(pathsIn);
  if ("RecordField" in node || "TupleElement" in node) {
    paths.push(pathOf(node as Projection).path.join("/"));
  }
  return paths;
}

function checkedGuest(root: string, path: string) {
  const graph = elaborateGraph(loadModuleGraph(path, root)) as CheckedGraph;
  const module = graph.Modules.modules.find(({ Module }) => Module.id === inputs.entry_path);
  assert.ok(module);
  const definitions = module.Module.program.Definitions.definitions;
  const tests = definitions.flatMap(definition =>
    typeof definition !== "string" && definition.Test ? [definition.Test.description.Named?.value] : []);
  assert.deepEqual(tests, [label]);
  const helpers = definitions.flatMap(definition =>
    typeof definition !== "string" && definition.Helper?.name === "choose" ? [definition.Helper] : []);
  assert.equal(helpers.length, 1);
  assert.deepEqual([...new Set(pathsIn(helpers[0].body))].sort(), [...fixture.projections].sort());
  const end = interpretProgram(graph, [{ RunTest: { module: inputs.entry_path, index: 0 } }], inputs.entry_path);
  assert.equal(end.class, "finished", end.reason);
  assert.equal(end.cells.outcome, "completed");
  const { trace } = end.cells.guest as { trace: Trace };
  return trace.application_events.map(({ Emit }) => {
    assert.deepEqual(Emit.declaration, { AbiEvent: { module: inputs.entry_path, abi: "Observations", name: "Value" } });
    assert.equal(Emit.values.length, 1);
    const [value] = Emit.values;
    assert.equal(typeof value, "number");
    return value;
  });
}

async function nativeGuest(_root: string, path: string) {
  const directory = Bun.env.STARSTREAM_NESTED_RECORD_MATCH_GUEST_NATIVE;
  assert.ok(directory, "Set STARSTREAM_NESTED_RECORD_MATCH_GUEST_NATIVE to the pinned disclosure observer directory");
  const actualProvenance = await provenance(directory);
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), actualProvenance);
  const result = Bun.spawnSync([oraclePath(directory), path, "test", label]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { events: number[] }).events;
}

const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");
const events = await withWorkspaceFixture(inputs, mode === "--native" ? nativeGuest : checkedGuest);
assert.equal(events.length, 2);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(events) }, readings: [] }));
