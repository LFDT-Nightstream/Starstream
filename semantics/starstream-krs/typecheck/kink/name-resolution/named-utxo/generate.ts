import { deepStrictEqual, strictEqual } from "node:assert";
import { loadWorkspaceGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../run";
import { dependency, entry, fixtureRoot, testLabel } from "./source";

type CheckedCall = { callee: unknown; result: unknown };
type CheckedDefinition = string | {
  Utxo?: { name: string };
  Script?: { name: string; body: { Tail?: { value: { MethodCall?: CheckedCall & { receiver: { Call: CheckedCall } } } } } };
  Test?: { description: { Named?: { value: string } } };
};
type CheckedModule = { id: string; imports: Record<string, string>; program: { Definitions: { definitions: CheckedDefinition[] } } };
type Graph = { Modules: { modules: ({ Module: CheckedModule } | { Linked: CheckedModule })[] } };

const checked = elaborateGraph(loadWorkspaceGraph(fixtureRoot)) as Graph;
const modules = checked.Modules.modules.map((module) => "Module" in module ? module.Module : module.Linked);
const counter = modules.find(({ id }) => id === dependency);
const main = modules.find(({ id }) => id === entry);
strictEqual(main?.imports["./counter.star"], dependency);
strictEqual(counter?.program.Definitions.definitions.some((def) => typeof def !== "string" && def.Utxo?.name === "Counter"), true);
const definitions = main?.program.Definitions.definitions ?? [];
const run = definitions.flatMap((def) => typeof def !== "string" && def.Script?.name === "run" ? [def.Script] : [])[0];
const tests = definitions.flatMap((def) => typeof def !== "string" && def.Test ? [def.Test] : []);
strictEqual(tests[0]?.description.Named?.value, testLabel);
const call = run?.body.Tail?.value.MethodCall;
const identity = (kind: string, name: string) => ({ Declared: { module: dependency, kind, name } });
deepStrictEqual(call?.callee, { Method: { declaration: identity("Method", "Counter::value") } });
deepStrictEqual(call?.receiver.Call.callee, { Constructor: { declaration: identity("Constructor", "Counter::new") } });
deepStrictEqual(call?.receiver.Call.result, { Resource: { declaration: identity("Utxo", "Counter") } });
strictEqual(call?.result, "I64");
await Bun.write(new URL("./checked.json", import.meta.url), JSON.stringify(checked));
