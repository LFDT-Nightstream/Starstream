import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../run";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: Pick<WorkspaceFixture, "source" | "entry_path">;
};
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^[a-z-]+\.star$/);
const fixture = await Bun.file(join(import.meta.dir, "fixtures", inputs.entry_path)).bytes();
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(fixture));

type Diagnostic = { module: string; code: string; kind: string };
const codes = new Map([["let-else-fallthrough", "E0058"]]);
const expectedYieldCounts = new Map([
  ["enum-record-yield-return.star", 2],
  ["record-two-yields-return.star", 3],
  ["scalar-yield-return.star", 2],
]);

type Constructor = { Constructor?: { name: string; body: unknown } };
type Definition = { Utxo?: { name: string; parts: Constructor[] } };
type CheckedGraph = { Modules: { modules: { Module: {
  id: string;
  program: { Definitions: { definitions: Definition[] } };
} }[] } };

function yieldCount(body: unknown): number {
  if (Array.isArray(body)) return body.reduce((count, item) => count + yieldCount(item), 0);
  if (typeof body !== "object" || body === null) return 0;
  return Number(Object.hasOwn(body, "Yield")) + Object.values(body).reduce<number>((count, child) => count + yieldCount(child), 0);
}

function verifyConstructor(graph: CheckedGraph) {
  const module = graph.Modules.modules.find(({ Module }) => Module.id === inputs.entry_path);
  assert.ok(module);
  const resource = module.Module.program.Definitions.definitions.find(definition => definition.Utxo?.name === "Holder")?.Utxo;
  assert.ok(resource);
  const constructor = resource.parts.find(part => part.Constructor?.name === "new")?.Constructor;
  assert.ok(constructor);
  assert.equal(yieldCount(constructor.body), expectedYieldCounts.get(inputs.entry_path));
}

function krs(root: string, entry: string): Diagnostic[] {
  const checked = checkGraph(loadModuleGraph(entry, root));
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    verifyConstructor(checked.cells.typed_module_graph as CheckedGraph);
    assert.deepEqual(checked.cells.module_diagnostics, []);
    return [];
  }
  assert.equal(checked.class, "refused", checked.reason);
  const diagnostics = checked.cells.module_diagnostics as { Body: { module: string; reason: string } }[];
  assert.ok(diagnostics.length, `No checked diagnostics for ${checked.reason}`);
  return diagnostics.map(({ Body }) => {
    const code = codes.get(Body.reason);
    assert.ok(code, `Unexpected KRS diagnostic ${Body.reason}`);
    return { code, kind: "error", module: Body.module };
  });
}

async function native(root: string, entry: string): Promise<Diagnostic[]> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen 583a module checker");
  const sha = new Bun.CryptoHasher("sha256").update(await Bun.file(oracle).arrayBuffer()).digest("hex");
  assert.equal(sha, "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754");
  const result = Bun.spawnSync([oracle, entry, root]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] }).diagnostics;
}

const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");
const diagnostics = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, mode === "--native" ? native : krs);
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: JSON.stringify(diagnostics.map(({ module, code, kind }) => [module, code, kind])),
}, readings: [] }));
