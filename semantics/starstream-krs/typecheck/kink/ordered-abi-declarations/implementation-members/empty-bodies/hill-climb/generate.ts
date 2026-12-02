import { deepStrictEqual, ok } from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { readToml } from "../../../../../../kink-evidence";
import { loadModuleGraph } from "../../../../../../syntax/module-graph";

const parent = join(import.meta.dir, "..");
const generated = join(import.meta.dir, "generated");
type Flow = {
  corpus: { root: string };
  program: { id: string; inputs: { entry_path: string; source: { $file: string } } }[];
};
const { corpus, program } = await readToml<Flow>(join(parent, "FLOW.toml"));
await mkdir(generated, { recursive: true });
for (const { id, inputs: { entry_path: entry, source } } of program) {
  const { Modules: { modules, entries } } = loadModuleGraph(join(parent, corpus.root, source.$file));
  deepStrictEqual(entries, [entry]);
  ok(modules.length === 1 && "Module" in modules[0] && modules[0].Module.imports.$map.length === 0);
  const graph = { Modules: { modules, entries: entries.map($string => ({ $string })) } };
  await Bun.write(join(generated, `${id}.json`), JSON.stringify(graph) + "\n");
  await Bun.write(join(generated, `${id}.toml`), `[inputs]\nPGM = { "$data-file" = "${id}.json" }\n`);
}
