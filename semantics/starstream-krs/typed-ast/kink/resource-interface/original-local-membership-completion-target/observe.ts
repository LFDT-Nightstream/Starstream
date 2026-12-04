import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { fixtureCatalog } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/fixture-catalog";
import { canonicalJSON } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath, pinnedFile, provenance, repository } from "../../component-exports/original-named-types-completion-target/provenance";

type Kind = "utxo" | "token";
type Definition = string | { Utxo?: { name: string }; Token?: { name: string } };
type Source = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = {
  Modules: { entries: string[]; modules: ({ Module: Source } | { Linked: Source } | { Wasm: unknown })[] };
};
type WorldItem = { interface?: { id: number }; type?: number };
type World = { name: string; package: number; imports: Record<string, WorldItem>; exports: Record<string, WorldItem> };
type Interface = { name: string | null; package: number; types: Record<string, number> };
type Wit = {
  worlds: World[];
  packages: { name: string; worlds: Record<string, number>; interfaces: Record<string, number> }[];
  interfaces: Interface[];
  types: { name: string | null; kind: string | { type?: number | string }; owner: { interface?: number; world?: number } | null }[];
};
type Resource = { kind: Kind; id: number; owner: number };
type Membership = Record<string, { kind: Kind; importInterface: string; importAlias: string; exportInterface: string }>;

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
  const library = Buffer.from(await Bun.file(Bun.env.STARSTREAM_COMPLETION_SHA256LIB ?? join(repository, path)).bytes());
  assert.equal(Bun.CryptoHasher.hash("sha256", library, "hex"),
    "f008d04cb87b772888c59704e2a64449504f19974fcba1da8af3ee42a7647468");
  fixture.fixture_paths.push(path);
  fixture.fixture_sources.push({ $hex: library.toString("hex") });
}

function spelling(name: string) {
  assert.match(name, /^[A-Za-z][A-Za-z0-9_]*$/);
  return name.replace(/([a-z0-9])([A-Z])/g, "$1-$2").replaceAll("_", "-").toLowerCase();
}

async function checkedMembership(root: string, entry: string): Promise<Membership> {
  const hostFixture = inputs.entry_path === "blockheight.star" ? "cardano.wit"
    : inputs.entry_path === "import_public_key.star" ? "ledger.wit" : undefined;
  if (hostFixture) {
    const path = `starstream-to-wasm/wit/${hostFixture}`;
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, path)).bytes()), pinnedFile(path), path);
  }
  const { Modules: { entries, modules } } =
    elaborateGraph(loadModuleGraph(entry, root), await fixtureCatalog(inputs.entry_path)) as CheckedGraph;
  assert.deepEqual(entries, [inputs.entry_path]);
  const sources = modules.flatMap(node => "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : []);
  const [checked] = sources;
  assert.equal(sources.length, 1);
  assert.ok(checked);
  assert.equal(checked.id, inputs.entry_path);

  const result: Membership = {};
  for (const definition of checked.program.Definitions.definitions) {
    if (typeof definition === "string") continue;
    const resource = definition.Utxo ?? definition.Token;
    if (!resource) continue;
    const kind = definition.Utxo ? "utxo" : "token";
    const iface = spelling(resource.name);
    assert.ok(!Object.hasOwn(result, iface), iface);
    result[iface] = {
      kind, importInterface: `starstream:self/${iface}`,
      importAlias: `${kind === "utxo" ? "u" : "t"}-${iface}`, exportInterface: iface,
    };
  }
  return result;
}

function declaredResource(wit: Wit, owner: number): Resource | undefined {
  const iface = wit.interfaces[owner];
  assert.ok(iface, owner);
  const resources = Object.entries(iface.types).flatMap(([name, id]): Resource[] => {
    const type = wit.types[id];
    assert.ok(type, name);
    if (type.kind !== "resource") return [];
    assert.equal(type.name, name);
    assert.equal(type.owner?.interface, owner);
    assert.ok(name === "utxo" || name === "token", name);
    return [{ kind: name, id, owner }];
  });
  assert.ok(resources.length <= 1, owner);
  return resources[0];
}

async function nativeMembership(_root: string, entry: string): Promise<Membership> {
  const directory = Bun.env.STARSTREAM_AGGREGATE_TYPES_NATIVE;
  assert.ok(directory, "Set STARSTREAM_AGGREGATE_TYPES_NATIVE to the pinned single-file Resolve decoder output directory");
  const executable = oraclePath(directory);
  const { native_revision, observer_source_sha256, binary_sha256 } = await Bun.file(executable + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  const native = Bun.spawnSync([executable, entry]);
  assert.equal(native.exitCode, 0, native.stderr.toString());
  const { world, wit } = JSON.parse(native.stdout.toString()) as { world: number; wit: Wit };
  const selected = wit.worlds[world];
  assert.ok(selected);
  assert.equal(selected.name, "root");
  assert.equal(wit.packages[selected.package]?.worlds[selected.name], world);

  const imported = new Map<string, Resource>();
  const exported = new Map<string, Resource>();
  for (const item of Object.values(selected.imports)) {
    if (!item.interface) continue;
    const { id } = item.interface;
    const iface = wit.interfaces[id];
    assert.ok(iface, id);
    const pkg = wit.packages[iface.package];
    assert.ok(pkg, id);
    if (pkg.name !== "starstream:self") continue;
    assert.ok(iface.name);
    assert.equal(pkg.interfaces[iface.name], id);
    assert.ok(!imported.has(iface.name), iface.name);
    const resource = declaredResource(wit, id);
    assert.ok(resource, iface.name);
    imported.set(iface.name, resource);
  }
  for (const [name, item] of Object.entries(selected.exports)) {
    if (!item.interface) continue;
    const { id } = item.interface;
    const resource = declaredResource(wit, id);
    if (!resource) continue;
    const iface = wit.interfaces[id]!;
    assert.equal(iface.package, selected.package);
    assert.equal(iface.name, null);
    exported.set(name, resource);
  }
  assert.deepEqual([...exported.keys()].sort(), [...imported.keys()].sort());
  return Object.fromEntries([...imported].map(([iface, resource]) => {
    const ownExport = exported.get(iface)!;
    assert.equal(ownExport.kind, resource.kind);
    assert.notEqual(ownExport.id, resource.id, iface);
    assert.notEqual(ownExport.owner, resource.owner, iface);
    const aliases = Object.entries(selected.imports).flatMap(([label, item]) => {
      if (item.type === undefined) return [];
      const alias = wit.types[item.type];
      assert.ok(alias, label);
      if (typeof alias.kind === "string" || alias.kind.type !== resource.id) return [];
      assert.equal(alias.owner?.world, world);
      assert.equal(alias.name, label);
      return [label];
    });
    assert.equal(aliases.length, 1, iface);
    return [iface, {
      kind: resource.kind, importInterface: `starstream:self/${iface}`,
      importAlias: aliases[0]!, exportInterface: iface,
    }];
  }));
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const resources = await withWorkspaceFixture(fixture, mode === "--native" ? nativeMembership : checkedMembership);
const source_sha256 = Bun.CryptoHasher.hash("sha256", source, "hex");
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON({ source_sha256, resources }) }, readings: [] }));
