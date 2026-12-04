import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { interpretProgram } from "../../../run";

type Definition = string | { Test?: { description: { Named?: { value: string } } } };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: { modules: ({ Module: Module } | { Linked: Module })[] } };
type Trace = { application_events: { Emit: {
  declaration: { AbiEvent: { module: string; abi: string; name: string } }; values: unknown[];
} }[] };
type Input = Pick<WorkspaceFixture, "source" | "entry_path"> & { test_name: string };

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
assert.equal(protocol, "kink-implementation/6");
assert.ok(["record-fallback-shadow.star", "record-fallback-shadow-distinct-type.star"].includes(inputs.entry_path));
assert.equal(inputs.test_name, "Record variant let-else exits");
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.deepEqual(bytes, Buffer.from(await Bun.file(join(import.meta.dir, "../fixtures", inputs.entry_path)).bytes()));

const events = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, (root, path) => {
  const graph = elaborateGraph(loadModuleGraph(path, root)) as CheckedGraph;
  const modules = graph.Modules.modules.map(node => "Module" in node ? node.Module : node.Linked);
  const selected = modules.find(module => module.id === inputs.entry_path);
  assert.ok(selected);
  const tests = selected.program.Definitions.definitions.flatMap(definition =>
    typeof definition !== "string" && definition.Test ? [definition.Test.description.Named?.value] : []);
  assert.deepEqual(tests, [inputs.test_name]);
  const end = interpretProgram(graph, [{ RunTest: { module: inputs.entry_path, index: 0 } }], inputs.entry_path);
  assert.equal(end.class, "finished", end.reason);
  assert.equal(end.cells.outcome, "completed");
  const { trace } = end.cells.guest as { trace: Trace };
  assert.equal(trace.application_events.length, 2);
  return trace.application_events.map(({ Emit }) => {
    assert.deepEqual(Emit.declaration, { AbiEvent: { module: inputs.entry_path, abi: "Observations", name: "Value" } });
    assert.equal(Emit.values.length, 1);
    const [value] = Emit.values;
    assert.equal(typeof value, "number");
    return value;
  });
});

const source_sha256 = new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify({ source_sha256, events }) }, readings: [] }));
