import assert from "node:assert/strict";
import { join } from "node:path";
import { loadWorkspaceGraph } from "../../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../../typecheck/run";
import { interpretProgram } from "../../../../run";
import { canonicalJSON } from "../../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath, pin, provenance, repository } from "./provenance";

type Description = "Anonymous" | { Named: { value: string } };
type Test = { description: Description };
type Definition = string | { Test?: Test };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: { modules: ({ Module: Module } | { Linked: Module })[]; entries: string[] } };
type Code = { Return: { ty: string } } | { Discard: { next: Code } };
type LinkedTest = [{ EmbeddedTest?: { module: string; index: number } }, { Code?: { parameters: unknown[]; body: Code } }];
type LinkedImage = { image: { Linked: { callables: LinkedTest[] } } };
type Signature = { label: string; parameters: number; results: number };

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: WorkspaceFixture & { test_suite: string };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace, true);
assert.match(inputs.test_suite, /^[a-z_]+$/);
assert.equal(inputs.fixture_paths.length, inputs.fixture_sources.length);
for (const [path, source] of [
  [inputs.entry_path, inputs.source] as const,
  ...inputs.fixture_paths.map((path, index) => [path, inputs.fixture_sources[index]!] as const),
]) {
  const relative = `starstream-to-wasm/tests/multifile/${inputs.test_suite}/${path}`;
  const original = Bun.spawnSync(["git", "show", `${pin}:${relative}`], { cwd: repository });
  assert.equal(original.exitCode, 0, original.stderr.toString());
  assert.deepEqual(Buffer.from(source.$hex, "hex"), original.stdout, relative);
}

function checkedTests(root: string): Signature[] {
  const graph = elaborateGraph(loadWorkspaceGraph(root)) as CheckedGraph;
  assert.ok(graph.Modules.entries.includes(inputs.entry_path));
  const selected = interpretProgram(graph, [], inputs.entry_path);
  assert.equal(selected.class, "finished", selected.reason);
  assert.equal(selected.cells.outcome, "completed");
  const owned = new Set(selected.cells.host_modules as string[]);
  assert.ok(owned.has(inputs.entry_path));
  const callables = (selected.cells.guest as LinkedImage).image.Linked.callables;
  const modules = new Map(graph.Modules.modules.map(node => {
    const module = "Module" in node ? node.Module : node.Linked;
    const tests = module.program.Definitions.definitions.flatMap(definition =>
      typeof definition !== "string" && definition.Test ? [definition.Test] : []);
    return [module.id, tests] as const;
  }));
  const signatures = callables.flatMap(([id, linked]) => {
    if (!id.EmbeddedTest || !owned.has(id.EmbeddedTest.module)) return [];
    const { module, index } = id.EmbeddedTest;
    const declared = modules.get(module)?.[index];
    assert.ok(declared, "A linked test must resolve to a checked test in its declaring module");
    assert.ok(linked.Code, "Expected a linked routine for an embedded test");
    let cursor = linked.Code.body;
    while ("Discard" in cursor) cursor = cursor.Discard.next;
    assert.equal(cursor.Return.ty, "Unit", "Original test must have a unit result");
    const { description } = declared;
    return [{ label: description === "Anonymous" ? "" : description.Named.value,
      parameters: linked.Code.parameters.length, results: 0 }];
  });
  const checkedCount = [...owned].reduce((count, module) => count + (modules.get(module)?.length ?? 0), 0);
  assert.equal(signatures.length, checkedCount, "Some owned checked tests are missing from the linked image");
  return signatures;
}

async function nativeTests(root: string): Promise<Signature[]> {
  const directory = Bun.env.STARSTREAM_WORKSPACE_TEST_EXPORT_NATIVE;
  assert.ok(directory, "Set STARSTREAM_WORKSPACE_TEST_EXPORT_NATIVE to the pinned observer output directory");
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), await provenance(directory));
  const result = Bun.spawnSync([oraclePath(directory), root, inputs.entry_path]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { tests: Signature[] }).tests;
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const tests = await withWorkspaceFixture(inputs, mode === "--native" ? nativeTests : checkedTests);
tests.sort((left, right) => left.label.localeCompare(right.label) || left.parameters - right.parameters || left.results - right.results);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(tests) }, readings: [] }));
