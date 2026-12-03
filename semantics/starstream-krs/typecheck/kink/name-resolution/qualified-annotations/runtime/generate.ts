import { deepStrictEqual } from "node:assert";
import { loadFixtureGraph } from "../../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../run";
import { sourceBundle } from "./source";

type Signature = { local: string; parameters: unknown[]; result: unknown };
type LinkedModule = {
  id: string;
  bindings: { Binding: Signature }[];
  program: { Definitions: { definitions: (string | { Script?: { name: string; body: { LetValue?: { ty: unknown } } } })[] } };
};
type Graph = { Modules: { modules: ({ Module: unknown } | { Linked: LinkedModule })[] } };

const { entry, files: [[, main], ...dependencies] } = await sourceBundle();
const encode = (source: string) => ({ $hex: Buffer.from(source).toString("hex") });
const source = await loadFixtureGraph({
  entry_path: entry, workspace: true, source: encode(main),
  fixture_paths: dependencies.map(([path]) => path),
  fixture_sources: dependencies.map(([, text]) => encode(text)),
});
const graph = elaborateGraph(source) as Graph;
const root = graph.Modules.modules.find((module) => "Linked" in module && module.Linked.id === entry);
if (!root || !("Linked" in root)) throw new Error("Expected a linked scope for the fixture entry");
const point = { Record: { fields: ["x", "y", "w_z"].map((name) => ({ Named: { name, ty: "I64" } })) } };
deepStrictEqual(root.Linked.bindings.map(({ Binding: { local, parameters, result } }) => ({ local, parameters, result })), [
  { local: "Bridge::inspect", parameters: [point], result: "I64" },
]);
const run = root.Linked.program.Definitions.definitions.flatMap((definition) =>
  typeof definition !== "string" && definition.Script?.name === "run" ? [definition.Script] : [])[0];
deepStrictEqual(run?.body.LetValue?.ty, point);
await Bun.write(new URL("./checked.json", import.meta.url), JSON.stringify(graph));
