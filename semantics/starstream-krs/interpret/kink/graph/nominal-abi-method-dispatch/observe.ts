import assert from "node:assert/strict";
import { type WorkspaceFixture, loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { interpretProgram } from "../../../run";

type Declaration = { Declared: { module: string; kind: string; name: string } };
type Method = { UtxoAbiMethod: { owner: Declaration; abi: Declaration; name: string } };
type Call = { MethodCall: { callee: { Method: { declaration: Method } } } };
type Test = { Test: { body: { Discard: { value: { Emit: { arguments: Call[] } } } } } };
type CheckedGraph = { Modules: { modules: { Module: {
  id: string;
  program: { Definitions: { definitions: (Test | object | string)[] } };
} }[] } };
type Guest = { trace: { application_events: { Emit: { values: unknown[] } }[] } };

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
const graph = elaborateGraph(await loadFixtureGraph(inputs)) as CheckedGraph;
const entry = graph.Modules.modules.find(({ Module }) => Module.id === inputs.entry_path);
assert.ok(entry);
const tests = entry.Module.program.Definitions.definitions.filter((definition): definition is Test =>
  typeof definition === "object" && "Test" in definition);
assert.equal(tests.length, 1);
const [call] = tests[0].Test.body.Discard.value.Emit.arguments;
const { owner, abi, name } = call.MethodCall.callee.Method.declaration.UtxoAbiMethod;
assert.equal(owner.Declared.module, inputs.entry_path);
assert.equal(owner.Declared.kind, "Utxo");
assert.equal(abi.Declared.module, inputs.entry_path);
assert.equal(abi.Declared.kind, "Abi");

const end = interpretProgram(graph, [{ RunTest: { module: inputs.entry_path, index: 0 } }], inputs.entry_path);
assert.equal(end.class, "finished", end.reason);
assert.equal(end.cells.outcome, "completed");
const { trace } = end.cells.guest as Guest;
assert.equal(trace.application_events.length, 1);
const [{ Emit: { values } }] = trace.application_events;
assert.equal(values.length, 1);
assert.equal(typeof values[0], "number");

const diagnostic = JSON.stringify({
  resource: owner.Declared.name,
  abi: abi.Declared.name,
  method: name,
  value: values[0],
  source_sha256: Bun.CryptoHasher.hash("sha256", Buffer.from(inputs.source.$hex, "hex"), "hex"),
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
