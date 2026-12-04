import assert from "node:assert/strict";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../run";

type FixtureFile = { $file: string };
type FixtureInputs = Omit<WorkspaceFixture, "source" | "fixture_sources"> & {
  source: FixtureFile; fixture_sources: FixtureFile[];
};
type Declaration = { Declared: { module: string; kind: string; name: string } };
type LinkedModule = { id: string; bindings: { Binding: {
  local: string;
  target: { Local: { declaration: Declaration } } | { Host: unknown };
  parameters: unknown[];
  result: unknown;
} }[] };
type CheckedGraph = { Modules: { modules: ({ Linked: LinkedModule } | { Module: { id: string } })[] } };

const manifest = Bun.TOML.parse(await Bun.file(new URL("./FLOW.toml", import.meta.url)).text()) as {
  corpus: { root: string };
  program: { id: string; inputs: FixtureInputs }[];
};
const fixture = manifest.program.find(({ id }) => id === "same-alias-own-scope");
assert.ok(fixture);
const root = new URL(manifest.corpus.root, import.meta.url);
const bytes = async ({ $file }: FixtureFile) => ({
  $hex: Buffer.from(await Bun.file(new URL($file, root)).bytes()).toString("hex"),
});
const { source, fixture_sources } = fixture.inputs;
const graph = await loadFixtureGraph({ ...fixture.inputs, source: await bytes(source),
  fixture_sources: await Promise.all(fixture_sources.map(bytes)) });
const { Modules: { modules } } = elaborateGraph(graph) as CheckedGraph;
assert.deepEqual(modules.map(module => "Linked" in module ? module.Linked.id : module.Module.id).sort(),
  ["leaf.star", "main.star", "mid.star"]);

const bindings = (owner: string) => {
  const module = modules.find(module => "Linked" in module && module.Linked.id === owner);
  assert.ok(module && "Linked" in module, `Missing checked bindings for ${owner}`);
  return module.Linked.bindings.map(({ Binding: { local, target, parameters, result } }) => {
    assert.ok("Local" in target, `Expected source declaration for ${owner} ${local}`);
    return { local, declaration: target.Local.declaration.Declared, parameters, result };
  });
};
const binding = (local: string, module: string, name: string) => ({
  local, declaration: { module, kind: "Helper", name }, parameters: [], result: "I64",
});
const hiddenLeaf = binding("Hidden::leaf", "leaf.star", "leaf");
const mid = bindings("mid.star");
const main = bindings("main.star");
assert.deepEqual(mid, [hiddenLeaf]);
assert.deepEqual(main, [binding("Mid::mid", "mid.star", "mid"), hiddenLeaf]);
console.log(JSON.stringify({ "mid.star": mid, "main.star": main }, null, 2));
