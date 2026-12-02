import { isDeepStrictEqual } from "node:util";
import { join } from "node:path";

const namespace = "starstream";
const packageName = "std";
const interfaceName = "cardano";
const qualifiedPackage = `${namespace}:${packageName}`;
const contract = `${qualifiedPackage}/${interfaceName}`;
const nativeWit = join(import.meta.dir, "../../../starstream-to-wasm/wit/cardano.wit");

type WitFunction = { name: string; kind: string; params: unknown[]; result?: string };
type Wit = {
  packages: { name: string; interfaces: Record<string, number> }[];
  interfaces: { functions: Record<string, WitFunction> }[];
  worlds: { imports: Record<string, { interface?: { id: number } }> }[];
};

function cardanoInterface(path: string, requireImport: boolean): WitFunction[] {
  const result = Bun.spawnSync([Bun.env.WASM_TOOLS ?? "wasm-tools", "component", "wit", path, "--json"]);
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const wit = JSON.parse(result.stdout.toString()) as Wit;
  const id = wit.packages.find(({ name }) => name === qualifiedPackage)?.interfaces[interfaceName];
  if (id === undefined) throw new Error(`${path} is missing ${contract}`);
  if (requireImport && !wit.worlds.some(({ imports }) =>
    Object.values(imports).some((item) => item.interface?.id === id))) {
    throw new Error(`${path} does not import ${contract}`);
  }
  return Object.values(wit.interfaces[id].functions)
    .map(({ name, kind, params, result }) => ({ name, kind, params, result }))
    .sort((a, b) => a.name.localeCompare(b.name));
}

export function verifyComponentInterface(path: string) {
  const expected = cardanoInterface(nativeWit, false);
  const actual = cardanoInterface(path, true);
  if (!isDeepStrictEqual(actual, expected)) {
    throw new Error(`Emitted ${contract} interface ${JSON.stringify(actual)} differs from ${JSON.stringify(expected)}`);
  }
}

export async function auditBindings() {
  const expected = cardanoInterface(nativeWit, false).map(({ name, kind, params, result }) => {
    if (kind !== "freestanding" || params.length !== 0 || result !== "s64") {
      throw new Error(`Unhandled ${contract} signature for ${name}`);
    }
    const sourceName = name.replace(/-([a-z])/g, (_, c: string) => c.toUpperCase());
    return [`${contract}#${sourceName}`, { Runtime: {
      function: { Wit: { namespace, package: packageName, interface: interfaceName, name } },
      parameters: [],
      result: "I64",
    } }];
  });
  const catalog = await Bun.file(join(import.meta.dir, "../starstream-wit-bindings.json")).json() as { $map: [string, unknown][] };
  if (catalog.$map.length !== expected.length || !isDeepStrictEqual(new Map(catalog.$map), new Map(expected))) {
    throw new Error(`The Starstream binding catalog differs from ${contract}`);
  }
  return catalog;
}

if (import.meta.main) {
  const catalog = await auditBindings();
  console.log(`${catalog.$map.length} Starstream bindings match ${contract}`);
}
