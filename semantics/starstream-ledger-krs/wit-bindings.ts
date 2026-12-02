import { join } from "node:path";

const namespace = "starstream";
const packageName = "std";
const interfaceName = "ledger";
const assertion = "assert-transaction-signed-by";
const keyName = "public-key";
const nativeWit = join(import.meta.dir, "../../starstream-to-wasm/wit/ledger.wit");

type LedgerWit = {
  packages: { name: string; interfaces: Record<string, number> }[];
  interfaces: {
    types: Record<string, number>;
    functions: Record<string, { kind: string; params: { type: number | string }[]; result?: unknown }>;
  }[];
  types: { kind: { record?: { fields: { name: string; type: number | string }[] } } }[];
};

export function ledgerRuntimeBindings() {
  const result = Bun.spawnSync([Bun.env.WASM_TOOLS ?? "wasm-tools", "component", "wit", nativeWit, "--json"]);
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const wit = JSON.parse(result.stdout.toString()) as LedgerWit;
  const ledgerId = wit.packages.find(({ name }) => name === `${namespace}:${packageName}`)?.interfaces[interfaceName];
  if (ledgerId === undefined) throw new Error("Missing the native ledger WIT interface");
  const ledger = wit.interfaces[ledgerId];
  const signature = ledger.functions[assertion];
  const keyType = ledger.types[keyName];
  if (!signature || signature.kind !== "freestanding" || signature.params.length !== 1 ||
      keyType === undefined || signature.params[0].type !== keyType || signature.result !== undefined) {
    throw new Error(`Unexpected native ledger signature for ${assertion}`);
  }
  const fields = wit.types[keyType].kind.record?.fields;
  if (!fields?.length || fields.some(({ type }) => type !== "u64")) {
    throw new Error("Unsupported native public-key record layout");
  }
  const qualifiedInterface = `${namespace}:${packageName}/${interfaceName}`;
  const keyShape = { Record: { fields: fields.map(({ name }) => ({ Named: { name, ty: "U64" } })) } };
  return {
    [`${qualifiedInterface}#PublicKey`]: { Type: { interface: qualifiedInterface, name: keyName, ty: keyShape } },
    [`${qualifiedInterface}#${assertion.replaceAll("-", "_")}`]: { Runtime: {
      function: { Wit: { namespace, package: packageName, interface: interfaceName, name: assertion } },
      parameters: [keyShape],
      result: "Unit",
    } },
  };
}
