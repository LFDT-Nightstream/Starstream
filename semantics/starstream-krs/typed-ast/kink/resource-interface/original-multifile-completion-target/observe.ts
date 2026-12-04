import assert from "node:assert/strict";
import { interpretProgram } from "../../../../interpret/run";
import { loadWorkspaceGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { canonicalJSON, type ValueType } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { namedWitShapes, type WitResolve as NamedWitResolve } from "../../component-exports/original-named-types-completion-target/wit-shapes";
import { oraclePath, pin, pinnedFile, provenance, repository } from "../../component-imports/original-multifile-completion-target/provenance";

type Name = { name: string };
type HostImport = { Type?: { interface: string; name: string; ty: ValueType } };
type Definition = string | {
  Utxo?: Name;
  Token?: Name;
  Aggregate?: { name: string; shape: ValueType };
  HostImports?: { imports: { Import: { signature: HostImport } }[] };
};
type CheckedModule = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: { entries: string[]; modules: ({ Module: CheckedModule } | { Linked: CheckedModule })[] } };
type WorldItem = { interface?: { id: number }; type?: number };
type WitWorld = { name: string; package: number; imports: Record<string, WorldItem>; exports: Record<string, WorldItem> };
type WitInterface = { name: string | null; package: number; types: Record<string, number> };
type WitType = NamedWitResolve["types"][number] & { owner: { world?: number; interface?: number } | null };
type Wit = {
  worlds: WitWorld[];
  packages: { name: string; worlds: Record<string, number>; interfaces: Record<string, number> }[];
  interfaces: WitInterface[];
  types: WitType[];
};
type Resource = "utxo" | "token";
type Membership = {
  resources: { imports: Record<string, Resource>; exports: Record<string, Resource> };
  named_types: { imports: Record<string, string[]>; published: string[] };
};

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: WorkspaceFixture & { test_suite: string };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace, true);
assert.match(inputs.test_suite, /^[a-z_]+$/);
assert.equal(inputs.fixture_paths.length, inputs.fixture_sources.length);
const original = `starstream-to-wasm/tests/multifile/${inputs.test_suite}/`;
const inventory = Bun.spawnSync(["git", "-C", repository, "ls-tree", "-r", "--name-only", "-z", pin, "--", original]);
assert.equal(inventory.exitCode, 0, inventory.stderr.toString());
const paths = [inputs.entry_path, ...inputs.fixture_paths];
assert.deepEqual(paths.map(path => original + path).sort(), inventory.stdout.toString().split("\0").filter(Boolean).sort());
const sources = [inputs.source, ...inputs.fixture_sources];
const files = Object.fromEntries(paths.map((path, index) => {
  const source = Buffer.from(sources[index]!.$hex, "hex");
  assert.deepEqual(source, pinnedFile(original + path), path);
  return [path, Bun.CryptoHasher.hash("sha256", source, "hex")];
}));

function spelling(name: string) {
  assert.match(name, /^[A-Za-z][A-Za-z0-9_]*$/);
  return name.replace(/([a-z])([A-Z])/g, "$1-$2").replaceAll("_", "-").toLowerCase();
}

function addResource(members: Record<string, Resource>, name: string, kind: Resource) {
  assert.ok(!Object.hasOwn(members, name), `Duplicate resource interface ${name}`);
  members[name] = kind;
}

function empty(): Membership {
  return { resources: { imports: {}, exports: {} }, named_types: { imports: {}, published: [] } };
}

function checkedMembership(root: string): Membership {
  const checked = elaborateGraph(loadWorkspaceGraph(root)) as CheckedGraph;
  assert.ok(checked.Modules.entries.includes(inputs.entry_path));
  const selected = interpretProgram(checked, [], inputs.entry_path);
  assert.equal(selected.class, "finished", selected.reason);
  assert.equal(selected.cells.outcome, "completed");
  const owned = selected.cells.host_modules as string[];
  assert.ok(owned.includes(inputs.entry_path));
  const modules = new Map(checked.Modules.modules.map(node => {
    const module = "Module" in node ? node.Module : node.Linked;
    return [module.id, module] as const;
  }));

  const result = empty();
  for (const id of owned) {
    const module = modules.get(id);
    assert.ok(module, id);
    for (const definition of module.program.Definitions.definitions) {
      if (typeof definition === "string") continue;
      const resource = definition.Utxo ?? definition.Token;
      if (resource) {
        const name = spelling(resource.name);
        const kind = definition.Utxo ? "utxo" : "token";
        addResource(result.resources.imports, `starstream:self/${name}`, kind);
        addResource(result.resources.exports, name, kind);
      }
      if (definition.Aggregate) {
        const { name, shape } = definition.Aggregate;
        assert.ok(typeof shape === "object" && ("Record" in shape || "Enum" in shape));
        result.named_types.published.push(spelling(name));
      }
      for (const { Import: { signature } } of definition.HostImports?.imports ?? []) {
        const type = signature.Type;
        if (type && typeof type.ty === "object" && ("Record" in type.ty || "Enum" in type.ty)) {
          (result.named_types.imports[type.interface] ??= []).push(spelling(type.name));
        }
      }
    }
  }
  return result;
}

function resolvedInterface(wit: Wit, id: number) {
  const iface = wit.interfaces[id];
  assert.ok(iface);
  const pkg = wit.packages[iface.package];
  assert.ok(pkg);
  if (iface.name !== null) assert.equal(pkg.interfaces[iface.name], id);
  return { iface, pkg };
}

function declaredResource(wit: Wit, id: number, iface: WitInterface): Resource | undefined {
  const resources = Object.entries(iface.types).flatMap(([name, reference]): Resource[] => {
    const type = wit.types[reference];
    assert.ok(type, name);
    if (type.kind !== "resource") return [];
    assert.equal(type.owner?.interface, id);
    assert.equal(type.name, name);
    assert.ok(name === "utxo" || name === "token", name);
    return [name];
  });
  assert.ok(resources.length <= 1, id);
  return resources[0];
}

async function nativeMembership(root: string): Promise<Membership> {
  const directory = Bun.env.STARSTREAM_WORKSPACE_IMPORT_NATIVE;
  assert.ok(directory, "Set STARSTREAM_WORKSPACE_IMPORT_NATIVE to the pinned workspace decoder output directory");
  const executable = oraclePath(directory);
  const { native_revision, observer_source_sha256, binary_sha256 } = await Bun.file(executable + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  const native = Bun.spawnSync([executable, root, inputs.entry_path]);
  assert.equal(native.exitCode, 0, native.stderr.toString());
  const { world, wit } = JSON.parse(native.stdout.toString()) as { world: number; wit: Wit };
  const selected = wit.worlds[world];
  assert.ok(selected);
  assert.equal(selected.name, "root");
  assert.equal(wit.packages[selected.package]?.worlds[selected.name], world);

  const result = empty();
  for (const item of Object.values(selected.imports)) {
    if (!item.interface) continue;
    const { id } = item.interface;
    const { iface, pkg } = resolvedInterface(wit, id);
    const name = `${pkg.name}/${iface.name}`;
    if (pkg.name === "starstream:self") {
      const kind = declaredResource(wit, id, iface);
      assert.ok(kind, name);
      addResource(result.resources.imports, name, kind);
    }
    for (const [label, reference] of Object.entries(iface.types)) {
      const type = wit.types[reference];
      assert.ok(type, label);
      if (type.owner?.interface === id && typeof type.kind === "object"
        && ("record" in type.kind || "variant" in type.kind)) {
        assert.equal(type.name, label);
        (result.named_types.imports[name] ??= []).push(label);
      }
    }
  }
  for (const [name, item] of Object.entries(selected.exports)) {
    if (!item.interface) continue;
    const { id } = item.interface;
    const { iface } = resolvedInterface(wit, id);
    const kind = declaredResource(wit, id, iface);
    if (!kind) continue;
    assert.equal(iface.package, selected.package);
    assert.equal(iface.name, null);
    addResource(result.resources.exports, name, kind);
  }
  result.named_types.published = Object.keys(namedWitShapes(wit, world));
  return result;
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const membership = await withWorkspaceFixture(inputs, mode === "--native" ? nativeMembership : checkedMembership);
membership.named_types.published.sort();
for (const names of Object.values(membership.named_types.imports)) names.sort();
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: canonicalJSON({ entry: inputs.entry_path, files, ...membership }),
}, readings: [] }));
