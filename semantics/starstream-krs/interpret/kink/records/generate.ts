import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { checkedProgram } from "../../../typecheck/run";
import { invokeExport } from "../../run";

const generated = join(import.meta.dir, "generated");
const resourceName = "RecordBox";
const declaration = (kind: string, name: string) => ({ Declared: { module: "", kind, name } });
const resource = declaration("Utxo", resourceName);
const resourceType = { Resource: { declaration: resource } };
const field = (name: string, ty: unknown) => ({ Named: { name, ty } });
const flags = { Record: { fields: [field("byte", "U8"), field("enabled", "Bool")] } };
const key = { Record: { fields: [field("owner", "U64"), field("flags", flags)] } };
const record = (...fields: unknown[]) => ({ Record: { fields } });
const positiveFlags = record(7, true);
const wideOwner = JSON.rawJSON("9007199254740993");
const badKey = record(wideOwner, record(256, true));
const parameter = (name: string, ty: unknown) => ({ Value: { name, slot: 0, ty } });
const argument = (ty: unknown) => ({ ValueArgument: { slot: 0, ty } });
const tailUnit = { Tail: { value: "Unit" } };
const call = (callee: unknown, args: unknown[], result: unknown) => ({
  Call: { callee, arguments: args, result, origin: "Unlocated" },
});
const host = { Host: { function: { Wit: { namespace: "test", package: "host", interface: "callbacks", name: "inspect" } } } };

const artifact = { Definitions: { definitions: [
  { Utxo: {
    name: resourceName,
    fields: [{ Field: { name: "key", ty: key } }],
    parts: [
      { Constructor: {
        name: "start",
        parameters: [parameter("key", key)],
        body: { StorageWrite: {
          field: "key", value: argument(key), next: { Yield: { abis: [], next: tailUnit } },
        } },
      } },
      { PublicMethod: { method: { Method: {
        name: "consume", parameters: [], result: "Unit",
        body: { Discard: {
          value: call(host, [{ StorageRead: { field: "key", ty: key } }], key),
          next: "Resume",
        } },
      } } } },
    ],
  } },
  { Script: {
    name: "create", parameters: [parameter("flags", flags)], result: "Unit",
    body: { LetValue: {
      name: "key", slot: 1, ty: key, mutable: false,
      value: { Record: { fields: [{ Integer: { value: wideOwner, ty: "U64" } }, argument(flags)], ty: key } },
      next: { Discard: {
        value: call({ Constructor: { declaration: declaration("Constructor", `${resourceName}::start`) } },
          [{ ValueLocal: { slot: 1, ty: key } }], resourceType),
        next: tailUnit,
      } },
    } },
  } },
  { Script: {
    name: "spend", parameters: [{ Resource: { name: "input", slot: 0, declaration: resource } }], result: "Unit",
    body: { Tail: { value: { MethodCall: {
      receiver: { ResourceArgument: { slot: 0, declaration: resource } },
      callee: { Method: { declaration: declaration("Method", `${resourceName}::consume`) } },
      arguments: [], result: "Unit", origin: "Unlocated",
    } } } },
  } },
] } };

type Checkpoint = { resource: unknown; storage: Record<string, unknown>; point: number; arguments: unknown[]; locals: unknown };
const created = invokeExport(artifact, { contract: "", name: "create", arguments: [positiveFlags] });
const published = created.cells.guest_outcome as { Returned?: { resources: Record<number, { Live?: Checkpoint }> } };
const live = published.Returned?.resources[0]?.Live;
if (!live || created.cells.outcome !== "completed") throw new Error("Expected create to suspend a resource with a record field");
const { resource: owner, storage, point, arguments: saved, locals } = live;
const snapshot = (fields: Record<string, unknown>) => [{ Snapshot: { id: 0, resource: owner, storage: fields, point, arguments: saved, locals } }];
const input = [{ Handle: { id: 0, resource } }];
const result = (value: unknown) => [{ Result: { id: 0, value } }];
const bindings = await Bun.file(join(packageDirectory, "../cardano-ledger-krs/starstream-wit-bindings.json")).json();
const fieldOrder = checkedProgram(join(import.meta.dir, "field-order.star"), bindings);

await mkdir(generated, { recursive: true });
await Bun.write(join(generated, "program.json"), JSON.stringify(artifact));
await Bun.write(join(generated, "field-order.json"), JSON.stringify(fieldOrder));

for (const { id, entry, args, hydrated = [], replies = [], program = "program.json" } of [
  { id: "create", entry: "create", args: [positiveFlags] },
  { id: "invalid-argument", entry: "create", args: [record(7)] },
  { id: "restore-and-spend", entry: "spend", args: input, hydrated: snapshot(storage), replies: result(storage.key) },
  { id: "invalid-storage", entry: "spend", args: input, hydrated: snapshot({ key: badKey }) },
  { id: "invalid-reply", entry: "spend", args: input, hydrated: snapshot(storage), replies: result(badKey) },
  { id: "field-order", entry: "make_context", args: [], program: "field-order.json",
    replies: [{ Result: { id: 0, value: 11 } }, { Result: { id: 1, value: 22 } }] },
]) {
  const actions = [{ CallExport: { name: entry, arguments: args } }];
  await Promise.all([
    Bun.write(join(generated, `${id}.actions.json`), JSON.stringify(actions)),
    Bun.write(join(generated, `${id}.hydrated.json`), JSON.stringify(hydrated)),
    Bun.write(join(generated, `${id}.replies.json`), JSON.stringify(replies)),
    Bun.write(join(generated, `${id}.toml`), `[inputs]
PGM = { "$data-file" = ${JSON.stringify(program)} }
ACTIONS = { "$data-file" = "${id}.actions.json" }
HYDRATED = { "$data-file" = "${id}.hydrated.json" }
HOST_REPLIES = { "$data-file" = "${id}.replies.json" }
`),
  ]);
}
