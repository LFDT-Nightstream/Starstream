import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { basename, join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { checkGraph } from "../../../typecheck/run";
import { defect, sourceHashes, testName } from "./fixtures";

type Definition = string | { Test?: { description: { Named?: { value: string } } } };
type Graph = { Modules: { entries: string[]; modules: {
  Module: { id: string; program: { Definitions: { definitions: Definition[] } } };
}[] } };
const root = join(import.meta.dir, "fixtures");
for (const [name, sha256] of sourceHashes) {
  if (Bun.argv.includes("--defect-only") && name !== defect) continue;
  if (Bun.argv.includes("--agreement-only") && name === defect) continue;
  const source = join(root, name);
  assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(source).bytes(), "hex"), sha256);
  const checked = checkGraph(loadModuleGraph(source, root));
  assert.equal(checked.class, "finished", checked.reason);
  assert.equal(checked.cells.outcome, "completed");
  assert.deepEqual(checked.cells.module_diagnostics, []);
  const graph = checked.cells.typed_module_graph as Graph;
  assert.deepEqual(graph.Modules.entries, [name]);
  const [node] = graph.Modules.modules;
  assert.equal(graph.Modules.modules.length, 1);
  assert.equal(node.Module.id, name);
  const tests = node.Module.program.Definitions.definitions.flatMap((definition) =>
    typeof definition !== "string" && definition.Test ? [definition.Test.description.Named?.value] : []);
  assert.deepEqual(tests, [testName]);

  const target = join(import.meta.dir, name === defect ? "" : "agreement", "generated");
  await mkdir(target, { recursive: true });
  const id = basename(name, ".star");
  await Bun.write(join(target, id + ".typed.json"), JSON.stringify(graph));
  await Bun.write(join(target, id + ".toml"), `[inputs]
PGM = { "$data-file" = "${id}.typed.json" }
ENTRY = ${JSON.stringify(name)}
ACTIONS = [{ RunTest = { module = ${JSON.stringify(name)}, index = 0 } }]
`);
}
