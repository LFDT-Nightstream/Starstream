import { deepStrictEqual } from "node:assert";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../run";
import { sourceBundle, tupleBundle } from "./source";

type Callable = { name: string; result: unknown };
type CheckedModule = { id: string; program: { Definitions: { definitions: (string | { Helper?: Callable; Script?: Callable })[] } } };
type Graph = { Modules: { modules: ({ Module: CheckedModule } | { Linked: CheckedModule })[] } };

const { entry, files: [[, main], [recordPath, record]] } = await sourceBundle();
const encode = (source: string) => ({ $hex: Buffer.from(source).toString("hex") });
const source = await loadFixtureGraph({
  entry_path: entry, workspace: true, source: encode(main),
  fixture_paths: [recordPath], fixture_sources: [encode(record)],
});
const checked = elaborateGraph(source) as Graph;
const definitions = checked.Modules.modules.map((module) => "Module" in module ? module.Module : module.Linked)
  .find((module) => module.id === entry)?.program.Definitions.definitions;
const helper = definitions?.flatMap((definition) =>
  typeof definition !== "string" && definition.Helper?.name === "make" ? [definition.Helper] : [])[0];
deepStrictEqual(helper?.result, {
  Record: { fields: ["x", "y", "w_z"].map((name) => ({ Named: { name, ty: "I64" } })) },
});
await Bun.write(new URL("./checked.json", import.meta.url), JSON.stringify(checked));

const { entry: tupleEntry, files: [[, tupleSource]] } = await tupleBundle();
const tuple = elaborateGraph(await loadFixtureGraph({
  entry_path: tupleEntry, workspace: false, source: encode(tupleSource),
  fixture_paths: [], fixture_sources: [],
})) as Graph;
const tupleDefinitions = tuple.Modules.modules.flatMap((module) =>
  ("Module" in module ? module.Module : module.Linked).program.Definitions.definitions);
const rotated = tupleDefinitions.flatMap((definition) =>
  typeof definition !== "string" && definition.Script?.name === "rotated" ? [definition.Script] : [])[0];
deepStrictEqual(rotated?.result, {
  Tuple: { members: { More: { head: "Bool", rest: { More: { head: "U8", rest: "End" } } } } },
});
await Bun.write(new URL("./tuple-checked.json", import.meta.url), JSON.stringify(tuple));
