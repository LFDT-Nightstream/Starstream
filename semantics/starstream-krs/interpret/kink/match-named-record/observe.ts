import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { interpretProgram } from "../../run";
import { oraclePath, provenance } from "../disclosure-execution/provenance";

const cases = {
  "record-guest.star": { label: "Observe", calls: 2 },
  "alternate-name-field-guest.star": { label: "Observe", calls: 2 },
} as const;

type Input = Pick<WorkspaceFixture, "source"> & { entry_path: keyof typeof cases; test_name: string };
type Definition = string | {
  Test?: { description: { Named?: { value: string } } };
  Helper?: { name: string; body: unknown };
};
type RecordProjection = { receiver: { ValueArgument?: { ty: unknown }; ValueLocal?: { ty: unknown } }; index: number; ty: string };

function projectedFields(node: unknown): RecordProjection[] {
  if (typeof node !== "object" || node === null) return [];
  if ("RecordField" in node) return [node.RecordField as RecordProjection];
  return Object.values(node).flatMap(projectedFields);
}
type CheckedGraph = { Modules: { modules: { Module: { id: string; program: { Definitions: { definitions: Definition[] } } } }[] } };
type Trace = { application_events: { Emit: {
  declaration: { AbiEvent: { module: string; abi: string; name: string } }; values: unknown[];
} }[] };
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
assert.equal(protocol, "kink-implementation/6");
assert.ok(Object.hasOwn(cases, inputs.entry_path));
const fixture = cases[inputs.entry_path];
assert.equal(inputs.test_name, fixture.label);
const source = await Bun.file(join(import.meta.dir, "../../../typecheck/kink/match-named-record/fixtures", inputs.entry_path)).bytes();
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(source));

function checkedGuest(root: string, path: string) {
  const graph = elaborateGraph(loadModuleGraph(path, root)) as CheckedGraph;
  const module = graph.Modules.modules.find(({ Module }) => Module.id === inputs.entry_path);
  assert.ok(module);
  const tests = module.Module.program.Definitions.definitions.flatMap(definition =>
    typeof definition !== "string" && definition.Test ? [definition.Test.description.Named?.value] : []);
  assert.deepEqual(tests, [fixture.label]);
  const choose = module.Module.program.Definitions.definitions.flatMap(definition =>
    typeof definition !== "string" && definition.Helper?.name === "choose" ? [definition.Helper] : []);
  assert.equal(choose.length, 1);
  const fields = projectedFields(choose[0].body);
  const shape = { Record: { fields: [
    { Named: { name: "flag", ty: "Bool" } },
    { Named: { name: "value", ty: "I64" } },
  ] } };
  assert.deepEqual([...new Set(fields.map(({ index }) => index))].sort(), [0, 1]);
  for (const { receiver, index, ty } of fields) {
    const record = receiver.ValueArgument ?? receiver.ValueLocal;
    assert.ok(record);
    assert.deepEqual(record.ty, shape);
    assert.equal(ty, index === 0 ? "Bool" : "I64");
  }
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
  const directory = Bun.env.STARSTREAM_MATCH_NAMED_RECORD_GUEST_NATIVE;
  assert.ok(directory, "Set STARSTREAM_MATCH_NAMED_RECORD_GUEST_NATIVE to the pinned disclosure observer directory");
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), await provenance(directory));
  const result = Bun.spawnSync([oraclePath(directory), path, "test", fixture.label]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { events: number[] }).events;
}

const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");
const events = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, mode === "--native" ? nativeGuest : checkedGuest);
assert.equal(events.length, fixture.calls);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(events) }, readings: [] }));
