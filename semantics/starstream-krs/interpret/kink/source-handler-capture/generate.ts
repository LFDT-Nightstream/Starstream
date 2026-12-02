import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph, loadWorkspaceGraph } from "../../../syntax/module-graph";
import { checkGraph } from "../../../typecheck/run";
import { interpretProgram } from "../../run";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });

type Term = Record<string, any>;
const capture = (slot: number, ty: string) => ({ CaptureRead: { slot, ty } });
const local = (slot: number, ty: string) => ({ Local: { slot, ty } });
const parameter = (slot: number, ty: string) => ({ Argument: { slot, ty } });
const inherited = (slot: number, ty: string) => ({ Inherited: { slot, ty } });
const sum = (left: Term, right: Term) => ({ Binary: { op: "Add", ty: "I64", left, right } });

function firstHandler(at: Term) {
  assert.equal(at.TryWith.handlers.length, 1);
  return at.TryWith.handlers[0];
}

const original = await Bun.file(join(import.meta.dir, "fixtures", "handler-outer-read.star")).bytes();
assert.equal(new Bun.CryptoHasher("sha256").update(original).digest("hex"),
  "ede1c7f4f28dd1eb38144da6679c369a5dc38ac535e4767ae6926d21934095d4");

const cases = [
  { name: "handler-outer-read", module: "handler-outer-read.star", values: [7], args: [[]] },
  { name: "nested", module: "nested.star", values: [25, 11], args: [[11], []] },
  { name: "cross", module: "main.star", values: [15], args: [[]] },
  { name: "tuple-pattern-capture", module: "tuple-pattern-capture.star", values: [], args: [[]] },
  { name: "parameter-shadow", module: "parameter-shadow.star", values: [11, 7], args: [[11]] },
] as const;

for (const { name, module, values, args } of cases) {
  const source = join(import.meta.dir, "fixtures", name);
  const graph = name === "cross" ? loadWorkspaceGraph(source) : loadModuleGraph(source + ".star");
  const checked = checkGraph(graph);
  assert.equal(checked.class, "finished", `${name} ${checked.cells.outcome}/${checked.cells.reason}`);
  assert.equal(checked.cells.outcome, "completed", name);
  const artifact = checked.cells.typed_module_graph as { Modules: { modules: Term[] } };
  const selected = artifact.Modules.modules.map((node) => node.Module ?? node.Linked).find((node) => node.id === module);
  assert.ok(selected);
  const definitions = selected.program.Definitions.definitions;
  const exported = name === "cross" || name === "tuple-pattern-capture";
  const exportedArguments = name === "cross" ? [7] : [];
  const body = exported ? definitions.find((item: Term) => item.Script?.name === "run")?.Script.body
    : definitions.find((item: Term) => item.Test)?.Test.body;
  assert.ok(body);
  const binding = name === "tuple-pattern-capture" ? body.Assign.next.Assign : body.Let;
  if (name !== "tuple-pattern-capture") assert.equal(binding.mutable, false);
  const handler = firstHandler(binding.next);
  if (name === "handler-outer-read") {
    assert.equal(binding.name, "value");
    assert.deepEqual(handler.CapturingClause.captures, [local(binding.slot, "U32")]);
    assert.deepEqual(handler.CapturingClause.body.Tail.value, capture(0, "U32"));
  } else if (name === "nested") {
    assert.equal(binding.name, "seed");
    const outer = handler.CapturingClause;
    assert.deepEqual(outer.captures, [local(binding.slot, "I64")]);
    const inner = firstHandler(outer.body).CapturingClause;
    assert.deepEqual(inner.captures, [inherited(1, "I64"), parameter(0, "I64")]);
    assert.deepEqual(inner.body.Tail.value, sum(sum(capture(0, "I64"), capture(1, "I64")), capture(0, "I64")));
  } else if (name === "cross") {
    assert.equal(binding.name, "value");
    assert.deepEqual(handler.CapturingClause.captures, [local(binding.slot, "I64"), parameter(0, "I64")]);
    assert.deepEqual(handler.CapturingClause.body.Tail.value, sum(capture(0, "I64"), capture(1, "I64")));
  } else if (name === "tuple-pattern-capture") {
    assert.equal(binding.value.TupleElement.index, 0);
    assert.deepEqual(handler.CapturingClause.captures, [local(binding.slot, "I64")]);
    assert.deepEqual(handler.CapturingClause.body.Tail.value, capture(0, "I64"));
  } else {
    assert.ok(handler.Clause);
    assert.equal(handler.CapturingClause, undefined);
  }
  await Bun.write(join(generated, `${name}.typed.json`), JSON.stringify(artifact, null, 2));
  const invocation = exported ? `{ CallExport = { name = "run", arguments = ${JSON.stringify(exportedArguments)} } }`
    : `{ RunTest = { module = "${module}", index = 0 } }`;
  await Bun.write(join(generated, `${name}.toml`), `[provenance]
found_by = "Source checker derives immutable capture slots"

[inputs]
PGM = { "$data-file" = "${name}.typed.json" }
ENTRY = "${module}"
ACTIONS = [${invocation}]
`);
  if (!Bun.argv.includes("--exercise")) continue;
  const actions = exported ? [{ CallExport: { name: "run", arguments: exportedArguments } }] : [{ RunTest: { module, index: 0 } }];
  const end = interpretProgram(artifact, actions, module);
  await Bun.write(join(generated, `${name}.guest.json`), JSON.stringify(end, null, 2));
  assert.equal(end.class, "finished", `${name} ${end.cells.outcome}/${end.reason}`);
  assert.equal(end.cells.outcome, "completed");
  const guest = end.cells.guest as { effect_scopes: unknown[]; trace: { application_events: Term[]; instance_events: Term[] } };
  assert.deepEqual(guest.effect_scopes, []);
  assert.deepEqual(guest.trace.application_events.map(({ Emit }) => Emit.values), values.map(value => [value]));
  const raised = guest.trace.instance_events.flatMap(({ RaiseEffect }) => RaiseEffect ? [RaiseEffect] : []);
  const entered = guest.trace.instance_events.flatMap(({ EnterEffect }) => EnterEffect ? [EnterEffect] : []);
  assert.deepEqual(raised.map(({ arguments: observed }) => observed), args);
  assert.deepEqual(entered.map(({ arguments: observed }) => observed), args);
  if (name === "tuple-pattern-capture") {
    const returns = guest.trace.instance_events.flatMap(({ ReturnEffect }) => ReturnEffect ? [ReturnEffect.value] : []);
    assert.deepEqual(returns, [1]);
    assert.deepEqual(end.cells.guest_outcome, { Returned: { ty: "I64", value: 1, resources: {} } });
  }
  if (name === "cross") {
    assert.equal(raised[0].process.Coordinator.declaration.Declared.name, "child");
    assert.equal(entered[0].process.Coordinator.declaration.Declared.name, "run");
    const raiserEntry = guest.trace.instance_events.find(({ Enter }) =>
      Enter?.process.Coordinator?.id === raised[0].process.Coordinator.id)?.Enter;
    assert.deepEqual(raiserEntry?.arguments, [100, 200]);

    assert.notEqual(raised[0].process.Coordinator.id, entered[0].process.Coordinator.id);
  }
  console.log(JSON.stringify({ name, outcome: end.cells.outcome, values, args, scopes_closed: true }));
}

for (const [name, outcome, reason] of [
  ["read-after-subject-mutation", "unsupported", "handler-capture"],
  ["aggregate-capture", "unsupported", "handler-capture"],
  ["immutable-outer-write", "rejected", "immutable-assignment"],
]) {
  const checked = checkGraph(loadModuleGraph(join(import.meta.dir, "fixtures", name + ".star")));
  assert.equal(checked.class, "refused", name);
  assert.equal(checked.cells.outcome, outcome, name);
  assert.equal(checked.cells.reason, reason, name);
  console.log(JSON.stringify({ name, outcome, reason }));
}
