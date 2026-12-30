import { deepStrictEqual, ok, strictEqual } from "node:assert/strict";
import { captureDetachedTokenGuest } from "../observe-krs";
import { emitBoundary, readFixture } from "./fixture";

type Parameters = { Value: { ty: unknown } }[];
type Fields = { Field: { name: string; ty: unknown } }[];
type Definition = string | { Script: { name: string; parameters: Parameters } } | { Token: { name: string; fields: Fields } };
type SourceModule = { id: string; program: { Definitions: { definitions: Definition[] } } };
type Checked = { Modules: { modules: ({ Module: SourceModule } | { Linked: SourceModule })[] } };

const inputs = await readFixture();
const { checked, instance_events, instances, tokens } = await captureDetachedTokenGuest(inputs);
const loaded = instance_events.flatMap(event => "DeclaredTokenLoaded" in event ? [event.DeclaredTokenLoaded] : []);
const rootEntries = instance_events.flatMap(event =>
  "Enter" in event && "Coordinator" in event.Enter.process ? [event.Enter] : []);
strictEqual(loaded.length, 1);
strictEqual(rootEntries.length, 1);
const [load] = loaded;
const [entry] = rootEntries;
strictEqual(load.owner, "Detached");
ok("Declared" in entry.target);
const coordinator = entry.target.Declared;
strictEqual(coordinator.name, "send_single_token");
const [recipient, argument] = entry.arguments;
strictEqual(entry.arguments.length, 2);
deepStrictEqual(argument, { TokenHandle: { id: load.id } });
ok(recipient && typeof recipient === "object" && "Record" in recipient);
const fields = (recipient.Record as { fields: unknown[] }).fields;
strictEqual(fields.length, 1);
const [value] = fields;
ok(typeof value === "number" && Number.isSafeInteger(value));

const modules = (checked as Checked).Modules.modules.map(module => "Module" in module ? module.Module : module.Linked);
const definitions = (id: string) => {
  const module = modules.find(module => module.id === id);
  ok(module, "Missing the checked declaration's owner module");
  return module.program.Definitions.definitions;
};
const script = definitions(coordinator.module)
  .find((definition): definition is Extract<Definition, { Script: unknown }> =>
    typeof definition === "object" && "Script" in definition && definition.Script.name === coordinator.name);
ok(script);
deepStrictEqual(script.Script.parameters.map(parameter => parameter.Value.ty),
  [{ Record: { fields: [{ Named: { name: "dummy", ty: "U64" } }] } }, "AnyToken"]);
const template = definitions(load.declaration.Declared.module)
  .find((definition): definition is Extract<Definition, { Token: unknown }> =>
    typeof definition === "object" && "Token" in definition && definition.Token.name === load.declaration.Declared.name);
ok(template);
strictEqual(template.Token.fields.length, 1);
const [{ Field: { name, ty } }] = template.Token.fields;
strictEqual(ty, "U64");

const process = instances.findIndex(steps => {
  const [start] = steps;
  return start?.event === "set_storage" && typeof start.kind === "object" &&
    steps.some(step => step.event === "enter_attach" && typeof start.kind === "object" &&
      step.token_type_id === start.kind.token.token_type_id);
});
ok(process > 0, "Expected the token's own setter and callback process");
const [setter] = instances[process];
ok(setter.event === "set_storage");
const attachments = instances[0].filter(step => step.event === "attach");
strictEqual(attachments.length, 1);
strictEqual(attachments[0].token, setter.entry_handle);
function encodeU64(value: unknown) {
  ok(typeof value === "number" && Number.isSafeInteger(value) && value >= 0, "Expected an exact u64 fixture value");
  const bits = BigInt.asUintN(64, BigInt(value));
  return [Number(bits & 0xffffffffn), Number(bits >> 32n), 0, 0];
}
const initial = encodeU64(load.storage[name]);
deepStrictEqual(setter.storage, initial);

const final = tokens[load.id].Declared;
strictEqual(final.index, load.index);
deepStrictEqual(final.declaration, load.declaration);
ok(typeof final.owner === "object" && "Attached" in final.owner);
const terminal = encodeU64(final.storage[name]);
emitBoundary({
  entry_binding: {
    recipient: { argument: 0, value },
    token: { argument: 1, index: load.index, process },
  },
  storage_boundary: { field: name, width: 64, token: load.index, setter: initial, terminal },
});
