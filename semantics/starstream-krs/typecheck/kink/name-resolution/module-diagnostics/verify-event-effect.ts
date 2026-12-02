import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { eventIdentity, type CheckedEvent } from "../../../../typed-ast/event";
import { elaborateGraph } from "../../../run";

type Effect = { effect: unknown; parameters: unknown[]; result: string };
type Script = {
  name: string;
  body: {
    Discard: {
      value: { Emit: { event: unknown; arguments: unknown[] } };
      next: { Tail: { value: { Raise: { effect: unknown; arguments: unknown[]; result: string } } } };
    };
  };
};
type Definition = string | (Partial<CheckedEvent<unknown>> & { Effect?: Effect; Script?: Script });
type Module = { id: string; imports: Record<string, string>; program: { Definitions: { definitions: Definition[] } } };
type Graph = { Modules: { modules: ({ Module: Module } | { Linked: Module })[] } };

async function source(path: string) {
  const file = Bun.file(new URL(path, import.meta.url));
  return { $hex: Buffer.from(await file.arrayBuffer()).toString("hex") };
}

const graph = await loadFixtureGraph({
  workspace: true,
  entry_path: "main.star",
  source: await source("./fixtures/named-event-effect.star"),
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

const definitions = dependency?.program.Definitions.definitions ?? [];
const event = definitions
  .flatMap((definition) => typeof definition !== "string" && definition.Event ? [definition.Event] : [])
  .find(({ declaration }) => eventIdentity(declaration).name === "Ping");
const effects = definitions.flatMap((definition) => typeof definition !== "string" && definition.Effect ? [definition.Effect] : []);
const run = importer?.program.Definitions.definitions
  .flatMap((definition) => typeof definition !== "string" && definition.Script ? [definition.Script] : [])
  .find(({ name }) => name === "run");
ok(event);
ok(run);
deepStrictEqual(event.parameters, [{ Parameter: { name: "x", slot: 0, ty: "I64" } }]);

const { value: { Emit: emit }, next: { Tail: { value: { Raise: raise } } } } = run.body.Discard;
const identity = { AbiEvent: { module: "defs.star", abi: "Events", name: "Ping" } };
deepStrictEqual(event.declaration, identity);
deepStrictEqual(emit.event, identity);
deepStrictEqual(emit.arguments, [{ Disclose: { value: { Integer: { ty: "I64", value: 1 } } } }]);
const ask = { Abi: { abi: "events", name: "ask" } };
deepStrictEqual(effects, [{ effect: ask, parameters: [], result: "I64" }]);
deepStrictEqual(raise, { effect: ask, arguments: [], result: "I64" });
console.log("Named event and effect aliases retain Ping and Events::Ask at the checked call sites");
