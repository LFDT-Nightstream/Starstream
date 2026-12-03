import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { checksum, fixtures, generated, sourcePath } from "./fixture";

await mkdir(generated, { recursive: true });
for (const id of fixtures) {
  const entry = id + ".star";
  const file = sourcePath(id);
  const source = await Bun.file(file).bytes();
  const { Modules: { entries, modules: [module, ...others] } } = loadModuleGraph(file);
  assert.deepEqual(entries, [entry]);
  assert.ok(module && "Module" in module && others.length === 0, entry);
  assert.equal(module.Module.id, entry);
  assert.deepEqual(module.Module.imports, { $map: [] });
  const graph = { Modules: { entries: [{ $string: entry }], modules: [module] } };
  await Bun.write(join(generated, id + ".json"), JSON.stringify(graph) + "\n");
  await Bun.write(join(generated, id + ".sha256"), checksum(source) + "\n");
  await Bun.write(join(generated, id + ".toml"), `[inputs]
PGM = { "$data-file" = "${id}.json" }

[provenance]
found_by = "authored nested sum return pair"
reason = "Exercise structural unification separately from the retained builtin sum representation"
`);
}
