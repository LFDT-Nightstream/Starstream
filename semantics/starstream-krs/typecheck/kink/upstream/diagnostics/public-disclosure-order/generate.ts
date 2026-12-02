import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../../syntax/module-graph";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const string = (value: string) => ({ $string: value });
for (const entry of Array.from(new Bun.Glob("*.star").scanSync(join(import.meta.dir, "fixtures"))).sort()) {
  const { Modules: { entries, modules } } = loadModuleGraph(join(import.meta.dir, "fixtures", entry));
  const [node, ...others] = modules;
  if (entries.length !== 1 || others.length || !node || !("Module" in node) || node.Module.imports.$map.length) {
    throw Error("Expected a single source module");
  }
  const graph = { Modules: { entries: entries.map(string), modules: [node] } };
  const id = entry.slice(0, -".star".length);
  await Bun.write(join(generated, id + ".json"), JSON.stringify(graph) + "\n");
  await Bun.write(join(generated, id + ".toml"), `[inputs]
PGM = { "$data-file" = "${id}.json" }

[provenance]
found_by = "${entry}"
reason = "Compare public local disclosure with failures and warnings at nearby statements."
`);
}
