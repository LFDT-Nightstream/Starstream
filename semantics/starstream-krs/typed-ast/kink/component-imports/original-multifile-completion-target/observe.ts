import assert from "node:assert/strict";
import { join } from "node:path";
import { interpretProgram } from "../../../../interpret/run";
import { runDefinition } from "../../../../krs-run";
import { loadWorkspaceGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { canonicalJSON } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { componentEventName, eventIdentity, type CheckedEvent } from "../../../event";
import { oraclePath, pin, pinnedFile, provenance, repository } from "./provenance";

type Declaration = { Declared: { module: string; kind: string; name: string } };
type Parameter = { Parameter: { name: string; ty: string } };
type Definition = string | { Event?: CheckedEvent<Parameter>["Event"] };
type Module = {
  id: string;
  imports: Record<string, string>;
  program: { Definitions: { definitions: Definition[] } };
  bindings?: { Binding: {
    target: { Coordinator?: { declaration: Declaration } };
    parameters: string[];
    result: string;
  } }[];
};
type Graph = { Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module })[] } };
type Candidate = { Export: { declaration: Declaration; spelling: string } };
type WitFunction = {
  kind: string;
  name: string;
  params: { name: string; type: string | number }[];
  result?: string | number;
};
type WitResolve = {
  worlds: { name: string; package: number; imports: Record<string, { interface?: { id: number } }> }[];
  packages: { name: string; worlds: Record<string, number>; interfaces: Record<string, number> }[];
  interfaces: { name: string; package: number; types: Record<string, number>; functions: Record<string, WitFunction> }[];
};
type Signature = { parameters: (string | [string, string])[]; results: string[] };
type Imports = Record<string, Record<string, Signature>>;

const coordinator = "starstream:contract/scripts";
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: WorkspaceFixture & { test_suite: string };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace, true);
assert.match(inputs.test_suite, /^[a-z_]+$/);
assert.equal(inputs.fixture_paths.length, inputs.fixture_sources.length);

const original = `starstream-to-wasm/tests/multifile/${inputs.test_suite}/`;
const originalPaths = Bun.spawnSync(["git", "-C", repository, "ls-tree", "-r", "--name-only", "-z", pin, "--", original]);
assert.equal(originalPaths.exitCode, 0, originalPaths.stderr.toString());
const workspacePaths = originalPaths.stdout.toString().split("\0").filter(Boolean);
assert.deepEqual([inputs.entry_path, ...inputs.fixture_paths].map(path => original + path).sort(), workspacePaths.sort());
const files = Object.fromEntries([
  [inputs.entry_path, inputs.source] as const,
  ...inputs.fixture_paths.map((path, index) => [path, inputs.fixture_sources[index]!] as const),
].map(([path, input]) => {
  const source = Buffer.from(input.$hex, "hex");
  assert.deepEqual(source, pinnedFile(original + path), path);
  return [path, Bun.CryptoHasher.hash("sha256", source, "hex")];
}));

function checkedScalar(type: string) {
  assert.match(type, /^(Bool|[IU](8|16|32|64))$/);
  return type.toLowerCase();
}

function witScalar(type: string | number) {
  assert.ok(typeof type === "string");
  assert.match(type, /^(bool|[su](8|16|32|64))$/);
  return type.replace(/^s/, "i");
}

function add(imports: Imports, iface: string, name: string, signature: Signature) {
  const members = imports[iface] ??= {};
  const previous = members[name];
  if (previous) assert.deepEqual(previous, signature, `${iface}/${name}`);
  else members[name] = signature;
}

async function checkedImports(root: string): Promise<Imports> {
  const graph = elaborateGraph(loadWorkspaceGraph(root)) as Graph;
  const { entries, modules } = graph.Modules;
  assert.ok(entries.includes(inputs.entry_path));
  const selected = interpretProgram(graph, [], inputs.entry_path);
  assert.equal(selected.class, "finished", selected.reason);
  assert.equal(selected.cells.outcome, "completed");
  const owned = new Set(selected.cells.host_modules as string[]);
  assert.ok(owned.has(inputs.entry_path));
  const byId = new Map(modules.map(node => {
    const module = "Module" in node ? node.Module : node.Linked;
    return [module.id, module] as const;
  }));
  const result: Imports = {};
  const providerCandidates = new Map<string, Candidate[]>();

  for (const id of owned) {
    const module = byId.get(id);
    assert.ok(module, id);
    for (const definition of module.program.Definitions.definitions) {
      if (typeof definition === "string" || !definition.Event) continue;
      const { declaration, parameters } = definition.Event;
      assert.equal(eventIdentity(declaration).module, id);
      const { abi, name } = componentEventName(declaration);
      add(result, `starstream:events/${abi}`, name, {
        parameters: parameters.map(({ Parameter: { name, ty } }) => [name.replaceAll("_", "-"), checkedScalar(ty)]),
        results: [],
      });
    }

    for (const { Binding: binding } of module.bindings ?? []) {
      const identity = binding.target.Coordinator?.declaration;
      if (!identity) continue;
      const { module: providerId, kind, name } = identity.Declared;
      assert.equal(kind, "Coordinator");
      assert.ok(entries.includes(providerId) && !owned.has(providerId));
      assert.ok(Object.values(module.imports).includes(providerId));
      const provider = byId.get(providerId);
      assert.ok(provider, providerId);
      let candidates = providerCandidates.get(providerId);
      if (!candidates) {
        const casePath = join(root, "component-exports.json");
        await Bun.write(casePath, JSON.stringify({
          inputs: { PGM: "Observe", CHECKED: provider.program, MODULE_ID: providerId },
        }));
        const projected = runDefinition("starstream-typed-ast", "component-exports", "--case", casePath);
        assert.equal(projected.class, "finished", projected.reason);
        candidates = projected.cells.candidates as Candidate[];
        providerCandidates.set(providerId, candidates);
      }
      const candidate = candidates.find(({ Export }) => Export.declaration.Declared.name === name);
      assert.ok(candidate, name);
      assert.deepEqual(candidate.Export.declaration, identity);
      add(result, coordinator, candidate.Export.spelling, {
        parameters: binding.parameters.map(checkedScalar),
        results: binding.result === "Unit" ? [] : [checkedScalar(binding.result)],
      });
    }
  }
  return result;
}

async function nativeImports(root: string): Promise<Imports> {
  const directory = Bun.env.STARSTREAM_WORKSPACE_IMPORT_NATIVE;
  assert.ok(directory, "Set STARSTREAM_WORKSPACE_IMPORT_NATIVE to the pinned native observer output directory");
  const executable = oraclePath(directory);
  const saved = await Bun.file(executable + ".provenance.json").json();
  const { native_revision, observer_source_sha256, binary_sha256 } = saved;
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  const process = Bun.spawnSync([executable, root, inputs.entry_path]);
  assert.equal(process.exitCode, 0, process.stderr.toString());
  const { world, wit } = JSON.parse(process.stdout.toString()) as { world: number; wit: WitResolve };
  const selected = wit.worlds[world];
  assert.ok(selected);
  assert.equal(selected.name, "root");
  assert.equal(wit.packages[selected.package]?.worlds[selected.name], world);
  const result: Imports = {};
  for (const item of Object.values(selected.imports)) {
    if (!item.interface) continue;
    const { id } = item.interface;
    const iface = wit.interfaces[id];
    assert.ok(iface);
    const pkg = wit.packages[iface.package];
    assert.ok(pkg);
    const owner = `${pkg.name}/${iface.name}`;
    const event = owner.startsWith("starstream:events/");
    if (!event && owner !== coordinator) continue;
    assert.equal(pkg.interfaces[iface.name], id);
    assert.deepEqual(iface.types, {});
    assert.ok(!Object.hasOwn(result, owner));
    result[owner] = {};
    for (const [name, fn] of Object.entries(iface.functions)) {
      assert.equal(name, fn.name);
      assert.equal(fn.kind, "freestanding");
      add(result, owner, name, {
        parameters: fn.params.map(({ name, type }) => event ? [name, witScalar(type)] : witScalar(type)),
        results: fn.result === undefined ? [] : [witScalar(fn.result)],
      });
    }
  }
  return result;
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const imports = await withWorkspaceFixture(inputs, mode === "--native" ? nativeImports : checkedImports);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON({ entry: inputs.entry_path, files, imports }) }, readings: [] }));
