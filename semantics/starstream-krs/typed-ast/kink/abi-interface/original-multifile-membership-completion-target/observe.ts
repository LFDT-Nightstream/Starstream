import assert from "node:assert/strict";
import { interpretProgram } from "../../../../interpret/run";
import { loadWorkspaceGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { canonicalJSON } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath, pin, pinnedFile, provenance, repository } from "../../component-imports/original-multifile-completion-target/provenance";

type Named = { name: string };
type Effect = { effect: { Abi: { abi: string; name: string } } };
type HostSignature = { Runtime: { function: { Wit: {
  namespace: string; package: string; interface: string; name: string;
} } } } | { Type: { interface: string; name: string } };
type Definition = string | {
  Abi?: { methods: { Method: Named }[] };
  Effect?: Effect;
  HostImports?: { imports: { Import: { signature: HostSignature } }[] };
};
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module })[] } };
type WitItems = Record<string, { interface?: { id: number } }>;
type Wit = {
  worlds: { name: string; package: number; imports: WitItems; exports: WitItems }[];
  packages: { name: string; worlds: Record<string, number>; interfaces: Record<string, number> }[];
  interfaces: { name: string; package: number; types: Record<string, number>; functions: Record<string, Named> }[];
};
type Members = { functions: Set<string>; types: Set<string> };
type Interfaces = Record<string, Members>;
type Membership = {
  explicit_host_imports: Interfaces;
  dynamic_utxo_imports: Interfaces;
  effect_imports: Interfaces;
  effect_handler_exports: Interfaces;
};

const dynamic = "starstream:contract/dynamic-utxo";
const effects = "starstream:effects";
const handlers = "starstream:effect-handler";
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
  const bytes = Buffer.from(sources[index]!.$hex, "hex");
  assert.deepEqual(bytes, pinnedFile(original + path), path);
  return [path, Bun.CryptoHasher.hash("sha256", bytes, "hex")];
}));

function empty(): Membership {
  return { explicit_host_imports: {}, dynamic_utxo_imports: {}, effect_imports: {}, effect_handler_exports: {} };
}

function sourceSpelling(name: string) {
  assert.match(name, /^[A-Za-z][A-Za-z0-9_]*$/);
  return name.replace(/([a-z0-9])([A-Z])/g, "$1-$2").replaceAll("_", "-").toLowerCase();
}

function isExplicitHost(owner: string) {
  return ![
    "starstream:std/builtin", "starstream:std/utxo-context", "starstream:contract/scripts", dynamic,
  ].includes(owner) && !["starstream:self/", "starstream:events/", `${effects}/`].some(prefix => owner.startsWith(prefix));
}

function add(interfaces: Interfaces, owner: string, role: keyof Members, name: string) {
  const members = interfaces[owner] ??= { functions: new Set(), types: new Set() };
  members[role].add(name);
}

function addHandlers(exports: Interfaces, value: unknown) {
  if (typeof value !== "object" || value === null) return;
  if ("TryWith" in value) {
    const { handlers: clauses } = value.TryWith as { handlers: ({ Clause: Effect } | { CapturingClause: Effect })[] };
    for (const clause of clauses) {
      const { effect: { Abi: { abi, name } } } = "Clause" in clause ? clause.Clause : clause.CapturingClause;
      add(exports, `${handlers}/${abi}`, "functions", name);
    }
  }
  for (const child of Object.values(value)) addHandlers(exports, child);
}

function checkedMembership(root: string): Membership {
  const graph = elaborateGraph(loadWorkspaceGraph(root)) as CheckedGraph;
  const { entries, modules } = graph.Modules;
  assert.ok(entries.includes(inputs.entry_path));
  const selected = interpretProgram(graph, [], inputs.entry_path);
  assert.equal(selected.class, "finished", selected.reason);
  assert.equal(selected.cells.outcome, "completed");
  const owned = selected.cells.host_modules as string[];
  assert.ok(owned.includes(inputs.entry_path));
  const byId = new Map(modules.map(node => {
    const module = "Module" in node ? node.Module : node.Linked;
    return [module.id, module] as const;
  }));

  const result = empty();
  for (const id of owned) {
    const module = byId.get(id);
    assert.ok(module, id);
    for (const definition of module.program.Definitions.definitions) {
      if (typeof definition === "string") continue;
      for (const { Method: { name } } of definition.Abi?.methods ?? []) {
        add(result.dynamic_utxo_imports, dynamic, "functions", sourceSpelling(name));
      }
      if (definition.Effect) {
        const { abi, name } = definition.Effect.effect.Abi;
        add(result.effect_imports, `${effects}/${abi}`, "functions", name);
      }
      for (const { Import: { signature } } of definition.HostImports?.imports ?? []) {
        if ("Runtime" in signature) {
          const fn = signature.Runtime.function.Wit;
          const owner = `${fn.namespace}:${fn.package}/${fn.interface}`;
          if (isExplicitHost(owner)) add(result.explicit_host_imports, owner, "functions", fn.name);
        } else {
          const { interface: owner, name } = signature.Type;
          if (isExplicitHost(owner)) add(result.explicit_host_imports, owner, "types", sourceSpelling(name));
        }
      }
      addHandlers(result.effect_handler_exports, definition);
    }
  }
  return result;
}

function membersByOwner(items: WitItems, wit: Wit, select: (owner: string) => Interfaces | undefined) {
  for (const item of Object.values(items)) {
    if (!item.interface) continue;
    const { id } = item.interface;
    const iface = wit.interfaces[id];
    assert.ok(iface, id);
    const pkg = wit.packages[iface.package];
    assert.ok(pkg, id);
    const owner = `${pkg.name}/${iface.name}`;
    const interfaces = select(owner);
    if (!interfaces) continue;
    assert.equal(pkg.interfaces[iface.name], id);
    assert.ok(!Object.hasOwn(interfaces, owner), owner);
    const functions = Object.entries(iface.functions).map(([name, fn]) => {
      assert.equal(fn.name, name);
      return name;
    });
    interfaces[owner] = { functions: new Set(functions), types: new Set(Object.keys(iface.types)) };
  }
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
  membersByOwner(selected.imports, wit, owner => {
    if (owner === dynamic) return result.dynamic_utxo_imports;
    if (owner.startsWith(`${effects}/`)) return result.effect_imports;
    if (isExplicitHost(owner)) return result.explicit_host_imports;
  });
  membersByOwner(selected.exports, wit, owner =>
    owner.startsWith(`${handlers}/`) ? result.effect_handler_exports : undefined);
  return result;
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const membership = await withWorkspaceFixture(inputs, mode === "--native" ? nativeMembership : checkedMembership);
const sets = Object.fromEntries(Object.entries(membership).map(([scope, interfaces]) => [
  scope, Object.fromEntries(Object.entries(interfaces).map(([owner, { functions, types }]) => [
    owner, { functions: [...functions].sort(), types: [...types].sort() },
  ])),
]));
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: canonicalJSON({ entry: inputs.entry_path, files, ...sets }),
}, readings: [] }));
