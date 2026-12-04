import assert from "node:assert/strict";
import { interpretProgram } from "../../../../run";
import { loadModuleGraph } from "../../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../../typecheck/run";
import { canonicalJSON } from "../../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { fixtures } from "./fixtures";
import { oraclePath, pinnedFile, provenance, runtimeCommon } from "./provenance";

type Description = "Anonymous" | { Named: { value: string } };
type Definition = string | { Test?: { description: Description } };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module })[] } };
type Methods = "End" | { Method: { name: string; rest: Methods } };
type Resource = { Live: { methods: Methods } };
type GuestEvent = { Create?: { handle: number }; Enter?: { target: unknown } };
type Output = { dropped: boolean; methods: string[][] };
type Observation = { label: string; outputs: Output[] };

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: Pick<WorkspaceFixture, "entry_path" | "source"> & { test_name: string };
};
assert.equal(protocol, "kink-implementation/6");
const selectedFixture = fixtures.find(row => row.entry === inputs.entry_path && row.test === inputs.test_name);
assert.ok(selectedFixture, "Expected one original embedded source and label");
const fixture = selectedFixture;
const label = "anonymous" in fixture ? "" : fixture.test;
const source = pinnedFile(`starstream-to-wasm/tests/inputs/${fixture.entry}`);
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), source);

function digestMethods(methods: Methods): string[][] {
  const words = [];
  for (let current = methods; current !== "End"; current = current.Method.rest) {
    const bytes = Buffer.from(new Bun.CryptoHasher("sha256").update(current.Method.name).digest());
    words.push([0, 8, 16, 24].map(offset => bytes.readBigUInt64LE(offset).toString()));
  }
  return words;
}

function checkedOutput(root: string, entry: string): Observation {
  const graph = elaborateGraph(loadModuleGraph(entry, root)) as CheckedGraph;
  assert.deepEqual(graph.Modules.entries, [fixture.entry]);
  const modules = graph.Modules.modules.map(node => "Module" in node ? node.Module : node.Linked);
  const selected = modules.find(module => module.id === fixture.entry);
  assert.ok(selected);
  const tests = selected.program.Definitions.definitions.flatMap(definition =>
    typeof definition !== "string" && definition.Test ? [definition.Test] : []);
  const declared = tests[fixture.index];
  assert.ok(declared);
  const checkedLabel = declared.description === "Anonymous" ? "" : declared.description.Named.value;
  assert.equal(checkedLabel, label);

  const test = { module: selected.id, index: fixture.index };
  const run = interpretProgram(graph, [{ RunTest: test }], selected.id);
  assert.equal(run.class, "finished", run.reason);
  assert.equal(run.cells.outcome, "completed");
  const { Returned: returned } = run.cells.guest_outcome as {
    Returned?: { ty: string; value: string; resources: Record<string, Resource> };
  };
  assert.ok(returned);
  assert.equal(returned.ty, "Unit");
  assert.equal(returned.value, "Unit");
  const { trace } = run.cells.guest as { trace: { instance_events: GuestEvent[] } };
  assert.deepEqual(trace.instance_events[0]?.Enter?.target, { EmbeddedTest: test });
  const allocations = trace.instance_events.flatMap(({ Create }) => Create ? [Create.handle] : []);
  assert.equal(new Set(allocations).size, allocations.length, "Guest allocations must have distinct handles");
  assert.equal(Object.keys(returned.resources).length, allocations.length,
    "The fresh test must return a context for each UTXO allocation");
  const outputs = allocations.map(handle => {
    const state = returned.resources[String(handle)];
    assert.ok(state?.Live, `Expected live returned resource ${handle}`);
    return { dropped: false, methods: digestMethods(state.Live.methods) };
  });
  return { label: checkedLabel, outputs };
}

async function nativeOutput(_root: string, entry: string): Promise<Observation> {
  const directory = Bun.env.STARSTREAM_EMBEDDED_OUTPUTS_NATIVE;
  assert.ok(directory, "Set STARSTREAM_EMBEDDED_OUTPUTS_NATIVE to the pinned embedded output observer directory");
  const executable = oraclePath(directory);
  const { native_revision, observer_source_sha256, binary_sha256, runtime_common_sha256 } =
    await Bun.file(executable + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  assert.equal(runtime_common_sha256, Bun.CryptoHasher.hash("sha256", pinnedFile(runtimeCommon), "hex"));
  const run = Bun.spawnSync([executable, entry, fixture.export]);
  assert.equal(run.exitCode, 0, run.stderr.toString());
  const observed = JSON.parse(run.stdout.toString()) as Observation & { export: string };
  assert.equal(observed.export, fixture.export);
  assert.equal(observed.label, label);
  return { label: observed.label, outputs: observed.outputs };
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const observation = await withWorkspaceFixture({ ...inputs, fixture_paths: [], fixture_sources: [], workspace: false },
  mode === "--native" ? nativeOutput : checkedOutput);
for (const output of observation.outputs) {
  output.methods.sort((left, right) => left.join(",").localeCompare(right.join(",")));
}
const source_sha256 = Bun.CryptoHasher.hash("sha256", source, "hex");
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON({ source_sha256, ...observation }) }, readings: [] }));
