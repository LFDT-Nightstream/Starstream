import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { fixtureEntries, fixtureSources } from "./fixtures";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const string = (value: string) => ({ $string: value });
for (const entry of fixtureEntries) {
  const [source] = fixtureSources(entry);
  const { Modules: { entries, modules } } = loadModuleGraph(join(import.meta.dir, "fixtures", source));
  assert.deepEqual(entries, [entry]);
  const graph = { Modules: {
    entries: entries.map(string),
    modules: modules.map(node => {
      if (!("Module" in node)) throw Error("Expected a Starstream source module");
      const { imports, ...module } = node.Module;
      return { Module: { ...module,
        imports: { $map: imports.$map.map(([path, target]) => [string(path), string(target)]) },
      } };
    }),
  } };
  const id = entry.slice(0, -".star".length);
  await Bun.write(join(generated, id + ".json"), JSON.stringify(graph) + "\n");
  await Bun.write(join(generated, id + ".toml"), `[inputs]
PGM = { "$data-file" = "${id}.json" }

[provenance]
found_by = "${source}"
reason = "Check the ordered nominal declaration and the typed member lookup that depends on it."
`);
}
