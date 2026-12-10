import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { ledgerRuntimeBindings } from "../../../../starstream-ledger-krs/wit-bindings";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";

const generated = join(import.meta.dir, "generated");
const declaration = (kind: string, name: string, module = "") => ({ Declared: { module, kind, name } });
const holder = declaration("Utxo", "Holder");
const holderType = { Resource: { declaration: holder } };
const createHolder = { Call: {
  callee: { Constructor: { declaration: declaration("Constructor", "Holder::start") } },
  arguments: [], result: holderType, origin: "Unlocated",
} };
const tailUnit = { Tail: { value: "Unit" } };
const parameter = (name: string, slot: number, ty: "AnyToken" | "AnyUtxo") => ({ Value: { name, slot, ty } });
const valueArgument = (slot: number, ty: "AnyToken" | "AnyUtxo") => ({ ValueArgument: { slot, ty } });
const transfer = (operation: "Attach" | "Detach", destination: unknown, next: unknown = tailUnit) => ({ Discard: {
  value: { MethodCall: {
    receiver: valueArgument(0, "AnyToken"), callee: { TokenOperation: { operation } },
    arguments: [destination], result: "Unit", origin: "Unlocated",
  } }, next,
} });
const tokenParameter = parameter("payment", 0, "AnyToken");
const firstDestination = parameter("holder", 1, "AnyUtxo");
const transferToFirst = (operation: "Attach" | "Detach") => transfer(operation, valueArgument(1, "AnyUtxo"));

const program = { Definitions: { definitions: [
  { Utxo: { name: "Holder", fields: [], parts: [
    { Constructor: { name: "start", parameters: [], body: { Yield: { abis: [], next: tailUnit } } } },
    { PublicMethod: { method: { Method: { name: "keep", parameters: [], result: "Unit", body: tailUnit } } } },
  ] } },
  { Script: { name: "send", parameters: [tokenParameter], result: "Unit", body: { LetResource: {
    name: "holder", slot: 1, declaration: holder, value: createHolder,
    next: transfer("Attach", { ResourceUpcast: { ty: "AnyUtxo", value: { ResourceLocal: { slot: 1, declaration: holder } } } }),
  } } } },
  { Script: { name: "attach_to", parameters: [tokenParameter, firstDestination], result: "Unit", body: transferToFirst("Attach") } },
  { Script: { name: "detach_from", parameters: [tokenParameter, firstDestination], result: "Unit", body: transferToFirst("Detach") } },
  { Script: { name: "move_to", parameters: [tokenParameter, firstDestination, parameter("destination", 2, "AnyUtxo")], result: "Unit",
    body: transfer("Detach", valueArgument(1, "AnyUtxo"), transfer("Attach", valueArgument(2, "AnyUtxo"))),
  } },
] } };

const detached = "Detached";
const attached = (utxo: number) => ({ Attached: { utxo } });
const token = (id: number, amount: number, owner: unknown = detached, attach = "Noop") => ({ Token: {
  id, interface: 3, storage: { Record: { fields: [amount] } }, owner,
  callbacks: { Callbacks: { attach, detach: "Noop" } },
} });
const snapshot = (id: number, resource = holder) => ({ Snapshot: { id, resource, point: 1, storage: {}, arguments: [], locals: {} } });
const payment = { TokenHandle: { id: 12 } };
const destination = (id: number, resource = holder) => ({ Handle: { id, resource } });
const sourceSnapshot = snapshot(7);
const existing = [sourceSnapshot, snapshot(8)];
const attachedToken = token(12, 42, attached(7));
const detachedToken = token(12, 42);
const sourceEntry = "attach-from-source.star";
const graph = elaborateGraph(loadModuleGraph(join(import.meta.dir, sourceEntry)));
const graphHolder = declaration("Utxo", "Holder", sourceEntry);
const paymentEntry = "pay_to_public_key.star";
const paymentGraph = elaborateGraph(loadModuleGraph(join(import.meta.dir, "../../../../../examples", paymentEntry)),
  ledgerRuntimeBindings());
const tokenEntry = "token_attach.star";
const tokenGraph = elaborateGraph(loadModuleGraph(join(import.meta.dir, "../../../../../starstream-to-wasm/tests/inputs", tokenEntry)));
const burnEntry = "token_mint_burn.star";
const burnGraph = elaborateGraph(loadModuleGraph(join(import.meta.dir, "../../../../../starstream-to-wasm/tests/inputs", burnEntry)));
const burnArgsEntry = "token_burn_args.star";
const burnArgsGraph = elaborateGraph(loadModuleGraph(join(import.meta.dir, "../../../../../starstream-to-wasm/tests/inputs", burnArgsEntry)));
const burnHandleEntry = "burn-handle.star";
const burnHandleGraph = elaborateGraph(loadModuleGraph(join(import.meta.dir, burnHandleEntry)));

await mkdir(generated, { recursive: true });
await Bun.write(join(generated, "program.json"), JSON.stringify(program));
await Bun.write(join(generated, "attach-from-source.json"), JSON.stringify(graph));
await Bun.write(join(generated, "payment-source.json"), JSON.stringify(paymentGraph));
await Bun.write(join(generated, "declared-token.json"), JSON.stringify(tokenGraph));
await Bun.write(join(generated, "declared-token-attach.toml"), `[inputs]
PGM = { "$data-file" = "declared-token.json" }
ENTRY = ${JSON.stringify(tokenEntry)}
ACTIONS = [{ RunTest = { module = ${JSON.stringify(tokenEntry)}, index = 0 } }]
`);
const linkedToken = declaration("Token", "MyToken", tokenEntry);
const linkedHolder = declaration("Utxo", "Holder", tokenEntry);
const loadedDeclared = (storage: unknown, target = linkedToken) => ({
  Declared: { id: 12, declaration: target, storage, owner: detached },
});
await Bun.write(join(generated, "loaded-declared-holder.json"), JSON.stringify([snapshot(7, linkedHolder)]));
await Bun.write(join(generated, "loaded-declared-actions.json"), JSON.stringify([{
  CallExport: { name: "attach_any", arguments: [payment, destination(7, linkedHolder)] },
}]));
for (const { filename, inputs } of [
  { filename: "load-declared", inputs: [loadedDeclared({ attached: 0 })] },
  { filename: "load-declared-invalid-storage", inputs: [loadedDeclared({ attached: true })] },
  { filename: "load-declared-missing-layout", inputs: [loadedDeclared({ attached: 0 }, linkedHolder)] },
  { filename: "load-declared-duplicate-id", inputs: [detachedToken, loadedDeclared({ attached: 0 })] },
]) {
  await Bun.write(join(generated, `${filename}.inputs.json`), JSON.stringify(inputs));
  await Bun.write(join(generated, `${filename}.toml`), `[inputs]
PGM = { "$data-file" = "declared-token.json" }
ENTRY = ${JSON.stringify(tokenEntry)}
ACTIONS = { "$data-file" = "loaded-declared-actions.json" }
HYDRATED = { "$data-file" = "loaded-declared-holder.json" }
TOKEN_INPUTS = { "$data-file" = "${filename}.inputs.json" }
`);
}
await Bun.write(join(generated, "declared-token-burn.json"), JSON.stringify(burnGraph));
await Bun.write(join(generated, "declared-token-burn.toml"), `[inputs]
PGM = { "$data-file" = "declared-token-burn.json" }
ENTRY = ${JSON.stringify(burnEntry)}
ACTIONS = [{ CallExport = { name = "call_token_mint", arguments = [] } }]
`);
await Bun.write(join(generated, "declared-token-burn-args.json"), JSON.stringify(burnArgsGraph));
await Bun.write(join(generated, "declared-token-burn-args.toml"), `[inputs]
PGM = { "$data-file" = "declared-token-burn-args.json" }
ENTRY = ${JSON.stringify(burnArgsEntry)}
ACTIONS = [{ RunTest = { module = ${JSON.stringify(burnArgsEntry)}, index = 0 } }]
`);
await Bun.write(join(generated, "burn-handle.json"), JSON.stringify(burnHandleGraph));
for (const name of ["burn_attached", "burn_twice", "burn_with_handle", "fail_burn"]) {
  await Bun.write(join(generated, `${name}.toml`), `[inputs]
PGM = { "$data-file" = "burn-handle.json" }
ENTRY = ${JSON.stringify(burnHandleEntry)}
ACTIONS = [{ CallExport = { name = ${JSON.stringify(name)}, arguments = [] } }]
`);
}
for (const { id, method, args, hydrated = [], tokens = [], artifact = "program.json", entry = "" } of [
  { id: "attach-existing", method: "attach_to", args: [payment, destination(7, graphHolder)], hydrated: [snapshot(7, graphHolder)],
    tokens: [token(41, 11), detachedToken], artifact: "attach-from-source.json", entry: sourceEntry },
  { id: "attach-created", method: "send", args: [payment], tokens: [detachedToken] },
  { id: "pay-to-public-key", method: "send_single_token", args: [{ Record: { fields: [17] } }, payment],
    tokens: [detachedToken], artifact: "payment-source.json", entry: paymentEntry },
  { id: "already-attached", method: "attach_to", args: [payment, destination(8)], hydrated: existing,
    tokens: [attachedToken] },
  { id: "unmodeled-callback", method: "attach_to", args: [payment, destination(7)], hydrated: [sourceSnapshot],
    tokens: [token(12, 42, detached, "Unmodeled")] },
  { id: "move-to-live-owner", method: "move_to", args: [payment, destination(7), destination(8)], hydrated: existing,
    tokens: [attachedToken] },
  { id: "detach-wrong-owner", method: "detach_from", args: [payment, destination(8)], hydrated: existing,
    tokens: [attachedToken] },
  { id: "unknown-token", method: "attach_to", args: [payment, destination(7)], hydrated: [sourceSnapshot] },
  { id: "missing-initial-owner", method: "send", args: [payment], tokens: [attachedToken] },
]) {
  await Promise.all([
    Bun.write(join(generated, `${id}.actions.json`), JSON.stringify([{ CallExport: { name: method, arguments: args } }])),
    Bun.write(join(generated, `${id}.hydrated.json`), JSON.stringify(hydrated)),
    Bun.write(join(generated, `${id}.tokens.json`), JSON.stringify(tokens)),
    Bun.write(join(generated, `${id}.toml`), `[inputs]
PGM = { "$data-file" = ${JSON.stringify(artifact)} }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = { "$data-file" = "${id}.actions.json" }
HYDRATED = { "$data-file" = "${id}.hydrated.json" }
TOKEN_INPUTS = { "$data-file" = "${id}.tokens.json" }
`),
  ]);
}
