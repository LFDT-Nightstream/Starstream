import { deepStrictEqual } from "node:assert";
import { fileURLToPath } from "node:url";
import { loadModuleGraph } from "../../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../run";
import { entry, fixtureRoot } from "./source";

type CheckedBinding = {
  Binding: {
    local: string;
    target: { Local: { declaration: { Declared: { module: string; kind: string; name: string } } } };
    parameters: string[];
    result: string;
  };
};
type Graph = {
  Modules: { modules: ({ Module: unknown } | { Linked: { id: string; bindings: CheckedBinding[] } })[] };
};

const graph = elaborateGraph(loadModuleGraph(
  fileURLToPath(new URL(entry, fixtureRoot)), fileURLToPath(fixtureRoot),
)) as Graph;
const candidate = graph.Modules.modules.find((module) => "Linked" in module && module.Linked.id === entry);
if (!candidate || !("Linked" in candidate)) throw new Error("Expected checked bindings for the fixture entry");
deepStrictEqual(candidate.Linked.bindings.map(({ Binding: { local, target, parameters, result } }) => {
  const { module, kind, name } = target.Local.declaration.Declared;
  return { local, module, kind, name, parameters, result };
}), [
  { local: "North::adjust", module: "north.star", kind: "Helper", name: "adjust", parameters: ["I64"], result: "I64" },
  { local: "South::base", module: "south.star", kind: "Helper", name: "base", parameters: [], result: "I64" },
  { local: "South::adjust", module: "south.star", kind: "Helper", name: "adjust", parameters: ["I64"], result: "I64" },
]);

await Bun.write(new URL("./checked.json", import.meta.url), JSON.stringify(graph));
