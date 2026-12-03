import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../../../syntax/module-graph";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const string = (value: string) => ({ $string: value });
for (const entry of ["named", "namespace", "collision", "hidden"]) {
  const { Modules: { entries, modules } } = loadModuleGraph(join(import.meta.dir, "fixtures", entry + ".star"));
  const graph = { Modules: {
    entries: entries.map(string),
    modules: modules.map((node) => {
      if (!("Module" in node)) throw Error("Expected a Starstream source module");
      const { imports, ...module } = node.Module;
      return { Module: { ...module,
        imports: { $map: imports.$map.map(([path, target]) => [string(path), string(target)]) },
      } };
    }),
  } };
  await Bun.write(join(generated, entry + ".json"), JSON.stringify(graph) + "\n");
  await Bun.write(join(generated, entry + ".toml"), `[inputs]
PGM = { "$data-file" = "${entry}.json" }

[provenance]
found_by = "${entry}.star and provider.star"
reason = "Check nominal ABI annotations and method lookup through a source-module import."
`);
}
