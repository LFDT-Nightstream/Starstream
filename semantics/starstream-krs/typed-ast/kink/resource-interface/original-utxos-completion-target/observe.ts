import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { canonicalJSON } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath, pinnedFile, provenance, repository } from "./provenance";

type Parameter = { name: string; ty: string };
type CheckedParameter = { Parameter: Parameter } | { Value: Parameter };
type AbiDeclaration = { Declared: { module: string; kind: "Abi"; name: string } };
type Method = { Method: { name: string; parameters: CheckedParameter[]; result: string; body: unknown } };
type Part = { Constructor: { name: string; parameters: CheckedParameter[]; body: unknown } }
  | { PrivateMethod: { method: Method } }
  | { PublicMethod: { method: Method } }
  | { AbiImplementation: { abi: AbiDeclaration; methods: Method[] } };
type Definition = string | { Utxo?: { name: string; parts: Part[] } };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: { modules: ({ Module: Module } | { Linked: Module } | { Wasm: unknown })[] } };
type Signature = { role: "constructor" | "method"; parameters: [string, string][]; results: string[] };
type Interface = Record<string, Signature>;
type Surface = "exports" | "imports";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: Pick<WorkspaceFixture, "entry_path" | "source"> & { needs_sha256lib?: boolean };
};
assert.equal(protocol, "kink-implementation/6");
const isHash = inputs.entry_path === "inputs/require_hash_preimage.star";
assert.equal(inputs.needs_sha256lib ?? false, isHash);
assert.ok(isHash || /^[a-z_]+\.star$/.test(inputs.entry_path));
if (isHash) {
  assert.equal(pinnedFile("starstream-to-wasm/tests/inputs/require_hash_preimage.star").toString(),
    "../../../examples/require_hash_preimage.star");
}
const source = isHash ? "examples/require_hash_preimage.star" : `starstream-to-wasm/tests/inputs/${inputs.entry_path}`;
const pinnedBytes = pinnedFile(source);
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), pinnedBytes, source);

const fixture: WorkspaceFixture = { ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] };
if (isHash) {
  const path = "target/wasm32-unknown-unknown/release/sha256lib.wasm";
  const binary = Buffer.from(await Bun.file(Bun.env.STARSTREAM_COMPLETION_SHA256LIB ?? join(repository, path)).bytes());
  assert.equal(Bun.CryptoHasher.hash("sha256", binary, "hex"),
    "f008d04cb87b772888c59704e2a64449504f19974fcba1da8af3ee42a7647468");
  fixture.fixture_paths.push(path);
  fixture.fixture_sources.push({ $hex: binary.toString("hex") });
}

function spelling(name: string) {
  assert.match(name, /^[A-Za-z][A-Za-z0-9_]*$/);
  return name.replace(/([a-z])([A-Z])/g, "$1-$2").replaceAll("_", "-").toLowerCase();
}

function scalar(ty: string) {
  assert.match(ty, /^(Bool|[IU](8|16|32|64))$/, `Unsupported explicit carrier ${ty}`);
  return ty.toLowerCase();
}

function parameters(parameters: CheckedParameter[]): [string, string][] {
  return parameters.map(parameter => {
    const { name, ty } = "Parameter" in parameter ? parameter.Parameter : parameter.Value;
    return [spelling(name), scalar(ty)];
  });
}

function method({ Method: definition }: Method): [string, Signature] {
  return [spelling(definition.name), {
    role: "method", parameters: parameters(definition.parameters),
    results: definition.result === "Unit" ? [] : [scalar(definition.result)],
  }];
}

function partBodies(part: Part): unknown[] {
  if ("Constructor" in part) return [part.Constructor.body];
  if ("PrivateMethod" in part) return [part.PrivateMethod.method.Method.body];
  if ("PublicMethod" in part) return [part.PublicMethod.method.Method.body];
  return part.AbiImplementation.methods.map(({ Method }) => Method.body);
}

function collectYieldLists(body: unknown, lists: AbiDeclaration[][]) {
  if (typeof body !== "object" || body === null) return;
  if ("Yield" in body) {
    const annotation = body.Yield as { abis: AbiDeclaration[]; next: unknown };
    lists.push(annotation.abis);
    collectYieldLists(annotation.next, lists);
    return;
  }
  for (const child of Object.values(body)) collectYieldLists(child, lists);
}

function abiKey({ Declared }: AbiDeclaration) {
  assert.equal(Declared.kind, "Abi");
  return canonicalJSON(Declared);
}

function alwaysExposedAbis(parts: Part[]): Set<string> {
  const lists: AbiDeclaration[][] = [];
  for (const part of parts) {
    for (const body of partBodies(part)) collectYieldLists(body, lists);
  }
  const [first = [], ...rest] = lists.map(abis => new Set(abis.map(abiKey)));
  return new Set([...first].filter(abi => rest.every(abis => abis.has(abi))));
}

function checkedInterfaces(root: string, entry: string, surface: Surface): Record<string, Interface> {
  const { Modules: { modules } } = elaborateGraph(loadModuleGraph(entry, root)) as CheckedGraph;
  const module = modules.flatMap(node => "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : [])
    .find(module => module.id === inputs.entry_path);
  assert.ok(module);
  const interfaces: Record<string, Interface> = {};
  for (const definition of module.program.Definitions.definitions) {
    if (typeof definition === "string" || !definition.Utxo) continue;
    const resource = definition.Utxo;
    const always = surface === "imports" ? alwaysExposedAbis(resource.parts) : undefined;
    const declarations: [string, Signature][] = resource.parts.flatMap(part => {
      if ("Constructor" in part) {
        const constructor = part.Constructor;
        return [[spelling(constructor.name), {
          role: "constructor", parameters: parameters(constructor.parameters), results: ["owner"],
        }] as [string, Signature]];
      }
      if ("PublicMethod" in part) return [method(part.PublicMethod.method)];
      if ("AbiImplementation" in part) {
        const { abi, methods } = part.AbiImplementation;
        return always === undefined || always.has(abiKey(abi)) ? methods.map(method) : [];
      }
      return [];
    });
    const name = spelling(resource.name);
    const members = Object.fromEntries(declarations);
    assert.equal(Object.keys(members).length, declarations.length, name);
    assert.ok(!Object.hasOwn(interfaces, name));
    interfaces[name] = members;
  }
  return interfaces;
}

async function nativeInterfaces(entry: string, surface: Surface): Promise<Record<string, Interface>> {
  const directory = Bun.env.STARSTREAM_UTXO_INTERFACE_NATIVE;
  assert.ok(directory, "Set STARSTREAM_UTXO_INTERFACE_NATIVE to the pinned observer output directory");
  const executable = oraclePath(directory);
  const { native_revision, observer_source_sha256, binary_sha256 } = await Bun.file(executable + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  const result = Bun.spawnSync([executable, entry]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const interfaces = JSON.parse(result.stdout.toString()) as Record<string, Record<Surface, Interface>>;
  return Object.fromEntries(Object.entries(interfaces).map(([name, members]) => [name, members[surface]]));
}

const flags = Bun.argv.slice(2);
assert.ok(flags.every(flag => flag === "--native" || flag === "--imports"));
assert.equal(new Set(flags).size, flags.length);
const surface = flags.includes("--imports") ? "imports" : "exports";
const members = await withWorkspaceFixture(fixture, (root, entry) => flags.includes("--native")
  ? nativeInterfaces(entry, surface)
  : checkedInterfaces(root, entry, surface));
const source_sha256 = Bun.CryptoHasher.hash("sha256", pinnedBytes, "hex");
console.log(JSON.stringify({
  end: "final", cells: { diagnostic: canonicalJSON({ source_sha256, [surface]: members }) }, readings: [],
}));
