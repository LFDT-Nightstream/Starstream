import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { fixtureCatalog } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/fixture-catalog";
import { canonicalJSON, type ValueType } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath, pinnedFile, provenance, repository } from "../../component-exports/original-named-types-completion-target/provenance";

type HostSignature = { Runtime: {
  function: { Wit: { namespace: string; package: string; interface: string; name: string } };
  parameters: ValueType[];
  result: ValueType;
} } | { Type: { interface: string; name: string; ty: ValueType } };
type Definition = string | { HostImports?: { imports: { Import: { signature: HostSignature } }[] } };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = {
  Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module } | { Wasm: unknown })[] };
};
type WitFunction = {
  name: string; kind: string; params: { name: string; type: string | number }[]; result?: string | number;
};
type WitType = {
  name: string | null;
  owner: { interface?: number; world?: number } | null;
  kind: string | { record: { fields: { name: string; type: string | number }[] } } | { type: string | number };
};
type WitResolve = {
  worlds: { name: string; package: number; imports: Record<string, { interface?: { id: number }; type?: number }> }[];
  packages: { name: string; worlds: Record<string, number>; interfaces: Record<string, number> }[];
  interfaces: { name: string; package: number; types: Record<string, number>; functions: Record<string, WitFunction> }[];
  types: WitType[];
};
type Member = { kind: "function"; parameters: string[]; results: string[] }
  | { kind: "type"; fields: [string, string][] };
type Imports = Record<string, Record<string, Member>>;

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

function explicitHost(iface: string) {
  return iface.startsWith("starstream:std/") && iface !== "starstream:std/builtin" && iface !== "starstream:std/utxo-context";
}

function checkedScalar(ty: ValueType): string {
  assert.ok(typeof ty === "string");
  assert.match(ty, /^(Bool|[IU](8|16|32|64))$/);
  return ty.toLowerCase();
}

function witScalar(ty: string | number) {
  assert.ok(typeof ty === "string");
  assert.match(ty, /^(bool|[su](8|16|32|64))$/);
  return ty.replace(/^s/, "i");
}

function add(imports: Imports, iface: string, name: string, member: Member) {
  const members = imports[iface] ??= {};
  assert.ok(!Object.hasOwn(members, name), `Duplicate host import ${iface}/${name}`);
  members[name] = member;
}

async function checkedImports(root: string, entry: string): Promise<Imports> {
  if (inputs.entry_path === "import_public_key.star" || inputs.entry_path === "blockheight.star") {
    const wit = inputs.entry_path === "blockheight.star" ? "starstream-to-wasm/wit/cardano.wit" : "starstream-to-wasm/wit/ledger.wit";
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, wit)).bytes()), pinnedFile(wit), wit);
  }
  const { Modules: { entries, modules } } =
    elaborateGraph(loadModuleGraph(entry, root), await fixtureCatalog(inputs.entry_path)) as CheckedGraph;
  assert.deepEqual(entries, [inputs.entry_path]);
  const sources = modules.flatMap(node => "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : []);
  assert.equal(sources.length, 1);
  const module = sources[0];
  assert.ok(module);
  assert.equal(module.id, inputs.entry_path);
  const imports: Imports = {};
  for (const definition of module.program.Definitions.definitions) {
    if (typeof definition === "string" || !definition.HostImports) continue;
    for (const { Import: { signature } } of definition.HostImports.imports) {
      if ("Runtime" in signature) {
        const { function: { Wit: fn }, parameters, result } = signature.Runtime;
        const iface = `${fn.namespace}:${fn.package}/${fn.interface}`;
        if (!explicitHost(iface)) continue;
        add(imports, iface, fn.name, {
          kind: "function", parameters: parameters.map(checkedScalar),
          results: result === "Unit" ? [] : [checkedScalar(result)],
        });
      } else {
        const { interface: iface, name, ty } = signature.Type;
        if (!explicitHost(iface)) continue;
        assert.ok(typeof ty === "object" && "Record" in ty);
        add(imports, iface, name, {
          kind: "type", fields: ty.Record.fields.map(({ Named }) => [Named.name, checkedScalar(Named.ty)]),
        });
      }
    }
  }
  return imports;
}

async function nativeImports(_root: string, entry: string): Promise<Imports> {
  const directory = Bun.env.STARSTREAM_AGGREGATE_TYPES_NATIVE;
  assert.ok(directory, "Set STARSTREAM_AGGREGATE_TYPES_NATIVE to the pinned named-type decoder output directory");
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

  const imports: Imports = {};
  for (const item of Object.values(selected.imports)) {
    if (!item.interface) continue;
    const { id } = item.interface;
    const witInterface = wit.interfaces[id];
    assert.ok(witInterface);
    const pkg = wit.packages[witInterface.package];
    assert.ok(pkg);
    const iface = `${pkg.name}/${witInterface.name}`;
    if (!explicitHost(iface)) continue;
    assert.equal(pkg.interfaces[witInterface.name], id);
    assert.ok(!Object.hasOwn(imports, iface));
    imports[iface] = {};

    for (const [name, fn] of Object.entries(witInterface.functions)) {
      assert.equal(fn.name, name);
      assert.equal(fn.kind, "freestanding");
      add(imports, iface, name, {
        kind: "function", parameters: fn.params.map(({ type }) => witScalar(type)),
        results: fn.result === undefined ? [] : [witScalar(fn.result)],
      });
    }
    for (const [name, typeId] of Object.entries(witInterface.types)) {
      const type = wit.types[typeId];
      assert.ok(type);
      assert.equal(type.name, name);
      assert.equal(type.owner?.interface, id);
      assert.ok(typeof type.kind === "object" && "record" in type.kind);

      const aliasId = selected.imports[name]?.type;
      assert.ok(aliasId !== undefined);
      const alias = wit.types[aliasId];
      assert.ok(alias && typeof alias.kind === "object" && "type" in alias.kind);
      assert.equal(alias.owner?.world, world);
      assert.equal(alias.kind.type, typeId);

      add(imports, iface, name, {
        kind: "type", fields: type.kind.record.fields.map(field => [field.name, witScalar(field.type)]),
      });
    }
  }
  return imports;
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const imports = await withWorkspaceFixture(fixture, mode === "--native" ? nativeImports : checkedImports);
const source_sha256 = Bun.CryptoHasher.hash("sha256", source, "hex");
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON({ source_sha256, imports }) }, readings: [] }));
