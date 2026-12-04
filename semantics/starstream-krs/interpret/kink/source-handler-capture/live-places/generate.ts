import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { checkGraph } from "../../../../typecheck/run";

const source = join(import.meta.dir, "../../../../typecheck/kink/upstream/diagnostics/handler-capture/fixtures");
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });

type CheckedBody = {
  Let?: { slot: number; mutable: boolean; next: CheckedBody };
  TryWith?: { handlers: { CapturingClause?: { captures: unknown[]; body: CheckedBody } }[] };
  Tail?: { value: unknown };
  AssignCapture?: { slot: number; value: unknown };
};
type CheckedProgram = { Modules: { modules: {
  Module: { program: { Definitions: { definitions: { Script?: { body: CheckedBody }; Test?: { body: CheckedBody } }[] } } };
}[] } };

function checkCaptureLayout(name: string, graph: CheckedProgram) {
  const definitions = graph.Modules.modules[0].Module.program.Definitions.definitions;
  const definition = definitions.find(({ Script, Test }) => Script || Test);
  const binding = (definition?.Script ?? definition?.Test)?.body.Let;
  assert.ok(binding, name);
  const outer = binding.next.TryWith?.handlers[0].CapturingClause;
  if (name === "local-shadow") {
    assert.equal(outer, undefined);
    return;
  }
  assert.equal(binding.mutable, true);
  assert.ok(outer, name);
  assert.deepEqual(outer.captures, [{ LocalPlace: { slot: binding.slot, ty: "I64" } }]);
  if (name === "read-after-subject-mutation") {
    assert.deepEqual(outer.body.Tail?.value, { CaptureRead: { slot: 0, ty: "I64" } });
  } else if (name === "assignment-unknown-name") {
    assert.equal(outer.body.AssignCapture?.slot, 0);
  } else if (name === "nested-captures") {
    const inner = outer.body.TryWith?.handlers[0].CapturingClause;
    assert.ok(inner, name);
    assert.deepEqual(inner.captures, [
      { InheritedPlace: { slot: 1, ty: "I64" } },
      { Argument: { slot: 0, ty: "I64" } },
    ]);
    assert.ok(inner.body.AssignCapture, name);
    assert.equal(inner.body.AssignCapture.slot, 0);
    assert.deepEqual(inner.body.AssignCapture.value, { CaptureRead: { slot: 1, ty: "I64" } });
  }
}

const cases = {
  "read-after-subject-mutation": "test",
  "assignment-unknown-name": "export",
  "nested-captures": "export",
  "local-shadow": "test",
  "capture-public-read-warning": "export",
} as const;

for (const [name, entry] of Object.entries(cases)) {
  const module = name + ".star";
  const checked = checkGraph(loadModuleGraph(join(source, module)));
  assert.equal(checked.class, "finished", `${name}: ${checked.cells.outcome}/${checked.cells.reason}`);
  assert.equal(checked.cells.outcome, "completed");
  const artifact = checked.cells.typed_module_graph as CheckedProgram;
  checkCaptureLayout(name, artifact);
  await Bun.write(join(generated, `${name}.typed.json`), JSON.stringify(artifact, null, 2) + "\n");
  const operation = entry === "test" ? `{ RunTest = { module = "${module}", index = 0 } }`
    : '{ CallExport = { name = "run", arguments = [] } }';
  await Bun.write(join(generated, `${name}.toml`), `[provenance]
found_by = "Original source capture diagnostic fixture"

[inputs]
PGM = { "$data-file" = "${name}.typed.json" }
ENTRY = "${module}"
ACTIONS = [${operation}]
`);
  console.log(name, "published");
}

const immutable = checkGraph(loadModuleGraph(join(source, "immutable-outer-write.star")));
assert.equal(immutable.class, "refused");
assert.equal(immutable.cells.outcome, "rejected");
assert.equal(immutable.cells.reason, "immutable-assignment");

const cleanup = checkGraph(loadModuleGraph(join(import.meta.dir, "fixtures/capture-cleanup.star")));
assert.equal(cleanup.class, "finished", String(cleanup.reason ?? cleanup.cells.reason));
assert.equal(cleanup.cells.outcome, "completed");
await Bun.write(join(generated, "capture-cleanup.typed.json"),
  JSON.stringify(cleanup.cells.typed_module_graph, null, 2) + "\n");
for (const action of ["return_early", "trap_in_handler"]) {
  await Bun.write(join(generated, `${action}.toml`), `[inputs]
PGM = { "$data-file" = "capture-cleanup.typed.json" }
ENTRY = "capture-cleanup.star"
ACTIONS = [{ CallExport = { name = "${action}", arguments = [] } }]
`);
}
