import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { entry, fixtureInputs, testName, variants, verifyFixtures, type Variant } from "./fixture";

await verifyFixtures();
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const declaration = (module: string, kind: string, name: string) => ({ Declared: { module, kind, name } });
type MethodExpr = { MethodCall: {
  callee: unknown; receiver: { Call: { callee: unknown; result: unknown } }; result: unknown;
} };
type Definition = {
  Utxo?: { name: string };
  Script?: { name: string; body: { Tail: { value: MethodExpr | { Binary: { left: MethodExpr; right: MethodExpr } } } } };
  Test?: { description: { Named?: { value: string } } };
};
type CheckedModule = { id: string; imports: Record<string, string>; program: { Definitions: { definitions: Definition[] } } };
type Graph = { Modules: { entries: string[]; modules: ({ Module: CheckedModule } | { Linked: CheckedModule })[] } };

for (const [variant, { owners }] of Object.entries(variants)) {
  const source = await fixtureInputs(variant as Variant);
  const graph = elaborateGraph(await loadFixtureGraph(source)) as Graph;
  const modules = graph.Modules.modules.map((term) => "Linked" in term ? term.Linked : term.Module);
  const main = modules.find(({ id }) => id === entry);
  assert.ok(main);
  assert.equal(main.program.Definitions.definitions.find(({ Test }) => Test)?.Test?.description.Named?.value, testName);
  const run = main.program.Definitions.definitions.find(({ Script }) => Script?.name === "run")?.Script;
  assert.ok(run);
  const value = run.body.Tail.value;
  const calls = "Binary" in value ? [value.Binary.left, value.Binary.right] : [value];
  assert.equal(calls.length, owners.length);
  for (const [index, { MethodCall: call }] of calls.entries()) {
    const module = owners[index];
    assert.equal(main.imports["./" + module], module);
    assert.ok(modules.find(({ id }) => id === module)?.program.Definitions.definitions
      .some(({ Utxo }) => Utxo?.name === "Counter"));
    assert.deepEqual(call.callee, { Method: { declaration: declaration(module, "Method", "Counter::value") } });
    assert.deepEqual(call.receiver.Call.callee, { Constructor: { declaration: declaration(module, "Constructor", "Counter::new") } });
    assert.deepEqual(call.receiver.Call.result, { Resource: { declaration: declaration(module, "Utxo", "Counter") } });
    assert.equal(call.result, "I64");
  }
  await Bun.write(join(generated, variant + ".json"), JSON.stringify(graph));
}
