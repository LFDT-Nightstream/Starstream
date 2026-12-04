import assert from "node:assert/strict";
import { join } from "node:path";
import { interpretProgram } from "../../../run";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { oraclePath, pinnedFile, provenance, runtimeCommon } from "../exports/embedded-output-context-completion-target/provenance";

const entryPath = "entry.star";
const providerPath = "provider.star";
const label = "Qualified Record Run";
const nativeExport = "test5";
type NamedTest = { description: { Named: { value: string } } };
type Definition = { Test?: NamedTest };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module })[] } };
type GuestEvent = { Enter?: { target: unknown }; Create?: { handle: number } };

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: WorkspaceFixture & { test_name: string };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, entryPath);
assert.equal(inputs.workspace, true);
assert.equal(inputs.test_name, label);
assert.deepEqual(inputs.fixture_paths, [providerPath]);
assert.equal(inputs.fixture_sources.length, 1);
const sourceHashes = [];
for (const [name, source] of [[entryPath, inputs.source], [providerPath, inputs.fixture_sources[0]]] as const) {
  const bytes = await Bun.file(join(import.meta.dir, "fixtures", name)).bytes();
  assert.deepEqual(Buffer.from(source.$hex, "hex"), Buffer.from(bytes));
  sourceHashes.push([name, Bun.CryptoHasher.hash("sha256", bytes, "hex")]);
}

function checkedOutput(root: string, entry: string) {
  const graph = elaborateGraph(loadModuleGraph(entry, root)) as CheckedGraph;
  assert.deepEqual(graph.Modules.entries, [entryPath]);
  const selected = graph.Modules.modules.map(node => "Module" in node ? node.Module : node.Linked)
    .find(module => module.id === entryPath);
  assert.ok(selected);
  const tests = selected.program.Definitions.definitions.flatMap(definition => definition.Test ? [definition.Test] : []);
  const labels = tests.map(test => test.description.Named.value);
  assert.deepEqual(labels, [label]);
  const test = { module: selected.id, index: 0 };
  const run = interpretProgram(graph, [{ RunTest: test }], selected.id);
  assert.equal(run.class, "finished", run.reason);
  assert.equal(run.cells.outcome, "completed");
  const { Returned: returned } = run.cells.guest_outcome as {
    Returned?: { ty: string; value: string; resources: Record<string, unknown> };
  };
  assert.ok(returned);
  assert.equal(returned.ty, "Unit");
  assert.equal(returned.value, "Unit");
  assert.deepEqual(returned.resources, {});
  const { trace } = run.cells.guest as { trace: { instance_events: GuestEvent[] } };
  assert.deepEqual(trace.instance_events[0]?.Enter?.target, { EmbeddedTest: test });
  const outputs = trace.instance_events.flatMap(({ Create }) => Create ? [Create.handle] : []);
  assert.deepEqual(outputs, []);
  return { completed: true, label: labels[0], outputs };
}

async function nativeOutput(_root: string, entry: string) {
  const directory = Bun.env.STARSTREAM_EMBEDDED_OUTPUTS_NATIVE;
  assert.ok(directory, "Set STARSTREAM_EMBEDDED_OUTPUTS_NATIVE to the pinned embedded output observer directory");
  const executable = oraclePath(directory);
  const { native_revision, observer_source_sha256, binary_sha256, runtime_common_sha256 } =
    await Bun.file(executable + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  assert.equal(runtime_common_sha256, Bun.CryptoHasher.hash("sha256", pinnedFile(runtimeCommon), "hex"));
  const run = Bun.spawnSync([executable, entry, nativeExport]);
  assert.equal(run.exitCode, 0, run.stderr.toString());
  const observed = JSON.parse(run.stdout.toString()) as { export: string; label: string; outputs: unknown[] };
  assert.equal(observed.export, nativeExport);
  assert.equal(observed.label, label);
  assert.deepEqual(observed.outputs, []);
  return { completed: true, label: observed.label, outputs: observed.outputs };
}

const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");
const observation = await withWorkspaceFixture(inputs, mode === "--native" ? nativeOutput : checkedOutput);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify({ sourceHashes, ...observation }) }, readings: [] }));
