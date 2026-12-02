import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadWorkspaceGraph } from "../../../../syntax/module-graph";
import { fixture } from "./source";

const { Modules: { modules, entries } } = loadWorkspaceGraph(fixture);
const string = (value: string) => ({ $string: value });
const graph = { Modules: {
  entries: entries.map(string),
  modules: modules.map((node) => {
    if (!("Module" in node)) throw new Error("Expected a Starstream source module");
    return { Module: { ...node.Module,
      imports: { $map: node.Module.imports.$map.map(([path, target]) => [string(path), string(target)]) },
    } };
  }),
} };

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
await Bun.write(join(generated, "source-graph.json"), `${JSON.stringify(graph)}\n`);
