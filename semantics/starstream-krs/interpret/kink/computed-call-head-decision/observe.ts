import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../typecheck/run";
import { interpretProgram } from "../../run";
import { oraclePath, provenance } from "../disclosure-execution/provenance";

type Input = Pick<WorkspaceFixture, "source" | "entry_path">;
type Result = { phase: "execution"; values: number[] } | { phase: "checking"; outcome: string; reason: string };
type Trace = { application_events: { Emit: {
  declaration: { AbiEvent: { module: string; abi: string; name: string } };
  values: [number];
} }[] };
const label = "Computed call head";

function execution(values: number[]): Result {
  assert.equal(values.length, 1);
  assert.ok(Number.isSafeInteger(values[0]));
  return { phase: "execution", values };
}

function krs(root: string, path: string, module: string): Result {
  const checked = checkGraph(loadModuleGraph(path, root));
  if (checked.class === "refused") {
    assert.equal(typeof checked.cells.outcome, "string");
    assert.ok(checked.reason);
    return { phase: "checking", outcome: checked.cells.outcome, reason: checked.reason };
  }
  assert.equal(checked.class, "finished");
  assert.deepEqual(checked.cells.module_diagnostics, []);
  const end = interpretProgram(checked.cells.typed_module_graph, [{ RunTest: { module, index: 0 } }], module);
  assert.equal(end.class, "finished", end.reason);
  assert.equal(end.cells.outcome, "completed");
  const { trace } = end.cells.guest as { trace: Trace };
  return execution(trace.application_events.map(({ Emit }) => {
    assert.deepEqual(Emit.declaration, { AbiEvent: { module, abi: "Observations", name: "Value" } });
    assert.equal(Emit.values.length, 1);
    return Emit.values[0];
  }));
}

async function native(path: string): Promise<Result> {
  const directory = Bun.env.STARSTREAM_COMPUTED_CALL_NATIVE;
  assert.ok(directory, "Set STARSTREAM_COMPUTED_CALL_NATIVE to the pinned disclosure observer directory");
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), await provenance(directory));
  const child = Bun.spawnSync([oraclePath(directory), path, "test", label]);
  assert.equal(child.exitCode, 0, child.stderr.toString());
  return execution((JSON.parse(child.stdout.toString()) as { events: number[] }).events);
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^[a-z-]+\.star$/);
const fixture = await Bun.file(join(import.meta.dir, "fixtures", inputs.entry_path)).bytes();
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(fixture));
const mode = Bun.argv[2];
assert.ok(mode === "native" || mode === "krs");
const result = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, (root, path) => mode === "native" ? native(path) : krs(root, path, inputs.entry_path));
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(result) }, readings: [] }));
