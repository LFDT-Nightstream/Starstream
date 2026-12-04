import assert from "node:assert/strict";
import { importPaths, loadWorkspaceGraph } from "../../../module-graph";
import { locatedSourceParser, type PathImportOrigin } from "../../../provenance/parse";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../workspace-fixture";

type Edge = PathImportOrigin & { target: string };
type Projection = Record<string, Edge[]>;
const request = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(request.protocol, "kink-implementation/6");
assert.equal(request.inputs.workspace, true);
const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");

const edges = await withWorkspaceFixture(request.inputs, (root): Projection => {
  if (mode === "--native") {
    const oracle = Bun.env.STARSTREAM_NATIVE_PATH_IMPORTS;
    assert.ok(oracle, "Set STARSTREAM_NATIVE_PATH_IMPORTS to the pinned workspace observer");
    const result = Bun.spawnSync([oracle, root]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    return JSON.parse(result.stdout.toString()) as Projection;
  }

  const bridge = Bun.env.STARSTREAM_KRS_LOCATED_PARSER;
  const ir = Bun.env.STARSTREAM_KRS_PARSE_IR;
  assert.ok(bridge && ir, "Set STARSTREAM_KRS_LOCATED_PARSER and STARSTREAM_KRS_PARSE_IR");
  const importsByModule = new Map<string, PathImportOrigin[]>();
  const parser = locatedSourceParser(bridge, ir, (id, _declarations, origins) => {
    assert.ok(Array.isArray(origins), `No path import sidecar for ${id}`);
    importsByModule.set(id, origins);
  });
  const { Modules: { modules } } = loadWorkspaceGraph(root, parser);
  return Object.fromEntries(modules.map(node => {
    if ("Wasm" in node) return [node.Wasm.id, []];
    const { id, imports, source } = node.Module;
    const paths = [...importPaths(source)];
    const origins = importsByModule.get(id);
    assert.ok(origins, `No parsed module ${id}`);
    assert.equal(origins.length, paths.length, id);
    const resolved = new Map(imports.$map);
    return [id, origins.map(({ definition, span }, index) => {
      const target = resolved.get(paths[index]!);
      assert.ok(target, `No resolution for import ${definition} in ${id}`);
      return { definition, target, span };
    })];
  }));
});
const sorted = Object.fromEntries(Object.keys(edges).sort().map(path => [
  path, edges[path]!.map(({ definition, span, target }) => ({ definition, span, target })),
]));
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(sorted) }, readings: [] }));
