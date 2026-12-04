import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { fixtureCatalog } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/fixture-catalog";
import { canonicalJSON, type ValueType } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath, pinnedFile, provenance, repository } from "../../component-exports/original-named-types-completion-target/provenance";

const effectsPackage = "starstream:effects";
const handlersPackage = "starstream:effect-handler";
type Parameter = { name: string; ty: ValueType };
type CheckedParameter = { Parameter: Parameter } | { Value: Parameter };
type Effect = {
  effect: { Abi: { abi: string; name: string } };
  parameters: CheckedParameter[];
  result: ValueType;
};
type Definition = string | { Effect?: Effect };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = {
  Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module } | { Wasm: unknown })[] };
};
type Signature = { parameters: [string, string][]; results: string[] };
type Exports = Record<string, Record<string, Signature>>;
type WitRef = number | string;
type WitFunction = { name: string; kind: string; params: { name: string; type: WitRef }[]; result?: WitRef };
type WitInterface = { name: string; package: number; functions: Record<string, WitFunction> };
type WitItems = Record<string, { interface?: { id: number } }>;
type WitResolve = {
  worlds: { name: string; package: number; imports: WitItems; exports: WitItems }[];
  packages: { name: string; worlds: Record<string, number>; interfaces: Record<string, number> }[];
  interfaces: WitInterface[];
  types: { kind: string | { tuple?: { types: WitRef[] } } }[];
};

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
const sourcePath = isHash ? "examples/require_hash_preimage.star" : `starstream-to-wasm/tests/inputs/${inputs.entry_path}`;
const source = pinnedFile(sourcePath);
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), source, sourcePath);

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

function checkedScalar(ty: ValueType) {
  assert.ok(typeof ty === "string");
  assert.match(ty, /^(Bool|[IU](8|16|32|64))$/);
  return ty.toLowerCase();
}

function checkedSignature(effect: Effect): Signature {
  return {
    parameters: effect.parameters.map(parameter => {
      const { name, ty } = "Parameter" in parameter ? parameter.Parameter : parameter.Value;
      return [spelling(name), checkedScalar(ty)];
    }),
    results: effect.result === "Unit" ? [] : [checkedScalar(effect.result)],
  };
}

function collectClauses(node: unknown, clauses: Effect[]) {
  if (typeof node !== "object" || node === null) return;
  if ("TryWith" in node) {
    const { handlers } = node.TryWith as { handlers: ({ Clause: Effect } | { CapturingClause: Effect })[] };
    for (const handler of handlers) clauses.push("Clause" in handler ? handler.Clause : handler.CapturingClause);
  }
  for (const child of Object.values(node)) collectClauses(child, clauses);
}

async function checkedHandlers(root: string, entry: string): Promise<Exports> {
  if (inputs.entry_path === "import_public_key.star" || inputs.entry_path === "blockheight.star") {
    const wit = inputs.entry_path === "blockheight.star" ? "starstream-to-wasm/wit/cardano.wit" : "starstream-to-wasm/wit/ledger.wit";
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, wit)).bytes()), pinnedFile(wit), wit);
  }
  const { Modules: { entries, modules } } =
    elaborateGraph(loadModuleGraph(entry, root), await fixtureCatalog(inputs.entry_path)) as CheckedGraph;
  assert.deepEqual(entries, [inputs.entry_path]);
  const sources = modules.flatMap(node => "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : []);
  assert.equal(sources.length, 1);
  const selected = sources[0];
  assert.ok(selected);
  assert.equal(selected.id, inputs.entry_path);

  const effects = new Map<string, Signature>();
  const clauses: Effect[] = [];
  for (const definition of selected.program.Definitions.definitions) {
    if (typeof definition === "string") continue;
    if (definition.Effect) {
      const { abi, name } = definition.Effect.effect.Abi;
      const key = `${abi}/${name}`;
      assert.ok(!effects.has(key), key);
      effects.set(key, checkedSignature(definition.Effect));
    }
    collectClauses(definition, clauses);
  }
  const exports: Exports = {};
  for (const clause of clauses) {
    const { abi, name } = clause.effect.Abi;
    const declaration = effects.get(`${abi}/${name}`);
    assert.ok(declaration, `Missing checked declaration for handler ${abi}/${name}`);
    const bound = checkedSignature(clause);
    assert.deepEqual(bound.parameters.map(([, ty]) => ty), declaration.parameters.map(([, ty]) => ty));
    assert.deepEqual(bound.results, declaration.results);
    const members = exports[`${handlersPackage}/${abi}`] ??= {};
    members[name] = declaration;
  }
  return exports;
}

function ownedInterfaces(items: WitItems, wit: WitResolve, packageName: string) {
  const interfaces = new Map<string, WitInterface>();
  for (const item of Object.values(items)) {
    if (!item.interface) continue;
    const { id } = item.interface;
    const iface = wit.interfaces[id];
    assert.ok(iface);
    const pkg = wit.packages[iface.package];
    assert.ok(pkg);
    if (pkg.name !== packageName) continue;
    assert.equal(pkg.interfaces[iface.name], id);
    assert.ok(!interfaces.has(iface.name), iface.name);
    interfaces.set(iface.name, iface);
  }
  return interfaces;
}

function witScalar(type: WitRef) {
  assert.ok(typeof type === "string");
  assert.match(type, /^(bool|[su](8|16|32|64))$/);
  return type.replace(/^s/, "i");
}

function declaredWitSignature(fn: WitFunction): Signature {
  return {
    parameters: fn.params.map(({ name, type }) => [name, witScalar(type)]),
    results: fn.result === undefined ? [] : [witScalar(fn.result)],
  };
}

function handlerSignature(fn: WitFunction, wit: WitResolve): Signature {
  const [frame, ...parameters] = fn.params;
  assert.deepEqual(frame, { name: "frame-id", type: "u32" });
  let results: string[] = [];
  if (fn.result !== "u8") {
    assert.ok(typeof fn.result === "number", "Expected a handler status carrier or status/payload tuple");
    const tuple = wit.types[fn.result]?.kind;
    assert.ok(tuple && typeof tuple === "object" && tuple.tuple);
    assert.equal(tuple.tuple.types.length, 2);
    const [status, payload] = tuple.tuple.types;
    assert.equal(status, "u8");
    results = [witScalar(payload!)];
  }
  return { parameters: parameters.map(({ name, type }) => [name, witScalar(type)]), results };
}

async function nativeHandlers(_root: string, entry: string): Promise<Exports> {
  const directory = Bun.env.STARSTREAM_AGGREGATE_TYPES_NATIVE;
  assert.ok(directory, "Set STARSTREAM_AGGREGATE_TYPES_NATIVE to the pinned decoder output directory");
  const executable = oraclePath(directory);
  const { native_revision, observer_source_sha256, binary_sha256 } = await Bun.file(executable + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  const result = Bun.spawnSync([executable, entry]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const { world, wit } = JSON.parse(result.stdout.toString()) as { world: number; wit: WitResolve };
  const selected = wit.worlds[world];
  assert.ok(selected);
  assert.equal(selected.name, "root");
  assert.equal(wit.packages[selected.package]?.worlds[selected.name], world);
  const effects = ownedInterfaces(selected.imports, wit, effectsPackage);
  const handlers = ownedInterfaces(selected.exports, wit, handlersPackage);
  const exports: Exports = {};
  for (const [abi, iface] of handlers) {
    const imports = effects.get(abi);
    assert.ok(imports, `Missing corresponding imported effect interface ${abi}`);
    const members: Record<string, Signature> = {};
    exports[`${handlersPackage}/${abi}`] = members;
    for (const [name, fn] of Object.entries(iface.functions)) {
      assert.equal(fn.name, name);
      assert.equal(fn.kind, "freestanding");
      const declared = imports.functions[name];
      assert.ok(declared, `Missing corresponding imported effect ${abi}/${name}`);
      assert.equal(declared.name, name);
      assert.equal(declared.kind, "freestanding");
      const signature = handlerSignature(fn, wit);
      assert.deepEqual(signature, declaredWitSignature(declared));
      members[name] = signature;
    }
  }
  return exports;
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const exports = await withWorkspaceFixture(fixture, mode === "--native" ? nativeHandlers : checkedHandlers);
const source_sha256 = Bun.CryptoHasher.hash("sha256", source, "hex");
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON({ source_sha256, exports }) }, readings: [] }));
