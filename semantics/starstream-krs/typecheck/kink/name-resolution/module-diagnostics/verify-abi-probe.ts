import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../run";

type Abi = { name: string; methods: unknown[] };
type Script = {
  name: string;
  body: {
    If: {
      condition: { HasAbi: { methods: string[]; receiver: unknown } };
      yes: {
        Discard: {
          value: { MethodCall: { callee: unknown; receiver: unknown; arguments: unknown[]; result: string } };
        };
      };
    };
  };
};
type Definition = string | { Abi?: Abi; Script?: Script };
type Module = { id: string; imports: Record<string, string>; program: { Definitions: { definitions: Definition[] } } };
type Graph = { Modules: { modules: ({ Module: Module } | { Linked: Module })[] } };

async function source(path: string) {
  const file = Bun.file(new URL(path, import.meta.url));
  return { $hex: Buffer.from(await file.arrayBuffer()).toString("hex") };
}

const graph = await loadFixtureGraph({
  workspace: true,
  entry_path: "main.star",
  source: await source("./fixtures/named-abi-probe.star"),
  fixture_paths: ["defs.star"],
  fixture_sources: [
    await source("../../../diagnostics-kink/upstream/fixtures/module_exports_all_local_definition_kinds/1/defs.star"),
  ],
});
const { Modules: { modules } } = elaborateGraph(graph) as Graph;
const checked = modules.map((module) => "Module" in module ? module.Module : module.Linked);
const dependency = checked.find(({ id }) => id === "defs.star");
const importer = checked.find(({ id }) => id === "main.star");
strictEqual(importer?.imports["./defs.star"], "defs.star");

const originalAbi = dependency?.program.Definitions.definitions
  .flatMap((definition) => typeof definition !== "string" && definition.Abi ? [definition.Abi] : [])
  .find(({ name }) => name === "Events");
const run = importer?.program.Definitions.definitions
  .flatMap((definition) => typeof definition !== "string" && definition.Script ? [definition.Script] : [])
  .find(({ name }) => name === "run");
ok(originalAbi);
ok(run);
deepStrictEqual(originalAbi.methods, [{ Method: { name: "tick", parameters: [], result: "Unit" } }]);

const { condition: { HasAbi: probe }, yes: { Discard: { value: { MethodCall: call } } } } = run.body.If;
deepStrictEqual(probe.methods, ["tick"]);
deepStrictEqual(call.callee, { AbiMethod: { name: "tick" } });
deepStrictEqual(call.receiver, probe.receiver);
deepStrictEqual(call.arguments, []);
strictEqual(call.result, "Unit");
console.log("Imported Events exposes tick() to the ABI probe and narrowed method call");
