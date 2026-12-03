import { deepStrictEqual } from "node:assert";
import { loadFixtureGraph } from "../../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../run";
import { sourceBundle } from "./source";

type RecordExpression = { fields: unknown[]; ty: { Record: { fields: unknown[] } } };
type Script = { name: string; body: { LetValue?: { value: { Record?: RecordExpression } } } };
type CheckedModule = { id: string; program: { Definitions: { definitions: (string | { Script?: Script })[] } } };
type Graph = { Modules: { modules: ({ Module: CheckedModule } | { Linked: CheckedModule })[] } };

const { entry, files: [[, main], [recordPath, record]] } = await sourceBundle();
const encode = (source: string) => ({ $hex: Buffer.from(source).toString("hex") });
const graph = await loadFixtureGraph({
  entry_path: entry, workspace: true, source: encode(main),
  fixture_paths: [recordPath], fixture_sources: [encode(record)],
});
const checked = elaborateGraph(graph) as Graph;
const definitions = checked.Modules.modules.map((module) => "Module" in module ? module.Module : module.Linked)
  .find((module) => module.id === entry)?.program.Definitions.definitions;
const run = definitions?.flatMap((definition) =>
  typeof definition !== "string" && definition.Script?.name === "run" ? [definition.Script] : [])[0];
const literal = run?.body.LetValue?.value.Record;
if (!literal) throw new Error("Expected a checked record initializer for run");
deepStrictEqual(literal.ty.Record.fields, ["x", "y", "w_z"].map((name) => ({ Named: { name, ty: "I64" } })));
deepStrictEqual(literal.fields, [13, 29, 7].map((value) => ({ Integer: { value, ty: "I64" } })));
await Bun.write(new URL("./checked.json", import.meta.url), JSON.stringify(checked));
