import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../run";

type Body = {
  LetValue: {
    ty: unknown;
    value: { Call: { callee: unknown; result: unknown } };
    next: {
      LetResource: {
        next: { Discard: { value: { MethodCall: { callee: unknown; receiver: unknown } } } };
      };
    };
  };
};
type Module = {
  id: string;
  imports: Record<string, string>;
  program: { Definitions: { definitions: (string | { Script?: { name: string; body: Body } })[] } };
};
type Graph = { Modules: { modules: ({ Module: Module } | { Linked: Module })[] } };

async function source(path: string) {
  const file = Bun.file(new URL(path, import.meta.url));
  return { $hex: Buffer.from(await file.arrayBuffer()).toString("hex") };
}

const graph = await loadFixtureGraph({
  workspace: true,
  entry_path: "main.star",
  source: await source("./fixtures/named-token-import.star"),
  fixture_paths: ["defs.star"],
  fixture_sources: [
    await source("../../../diagnostics-kink/upstream/fixtures/module_exports_all_local_definition_kinds/1/defs.star"),
  ],
});
const { Modules: { modules } } = elaborateGraph(graph) as Graph;
const importer = modules.map((module) => "Module" in module ? module.Module : module.Linked)
  .find(({ id }) => id === "main.star");
strictEqual(importer?.imports["./defs.star"], "defs.star");
const run = importer?.program.Definitions.definitions
  .flatMap((definition) => typeof definition !== "string" && definition.Script ? [definition.Script] : [])
  .find(({ name }) => name === "run");
ok(run);

const coin = { ConcreteToken: { declaration: { Declared: { module: "defs.star", kind: "Token", name: "Coin" } } } };
const mint = { TokenMint: { declaration: { Declared: { module: "defs.star", kind: "TokenMint", name: "Coin::create" } } } };
const local = run.body.LetValue;
deepStrictEqual(local.ty, coin);
deepStrictEqual(local.value.Call.callee, mint);
deepStrictEqual(local.value.Call.result, coin);

const attach = local.next.LetResource.next.Discard.value.MethodCall;
deepStrictEqual(attach.callee, { TokenOperation: { operation: "Attach" } });
deepStrictEqual(attach.receiver, { ValueLocal: { slot: 0, ty: coin } });
console.log("The Currency alias retains the original Coin type and mint target and the checked Attach receiver");
