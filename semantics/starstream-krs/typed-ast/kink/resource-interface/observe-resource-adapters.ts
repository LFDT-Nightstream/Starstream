import assert from "node:assert/strict";
import { basename, join } from "node:path";
import { interpretProgram } from "../../../interpret/run";
import { loadModuleGraph, loadWorkspaceGraph } from "../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { fixtureCatalog } from "../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/fixture-catalog";
import { canonicalJSON } from "../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath as singleOracle, provenance as singleProvenance } from "../component-exports/original-named-types-completion-target/provenance";
import { oraclePath as workspaceOracle, provenance as workspaceProvenance } from "../component-imports/original-multifile-completion-target/provenance";
import { pin, pinnedFile, repository } from "../component-exports/original-single-file/native-reference";
import { documentedContracts, membership, selectedAdapters, type Resolve, type ResourceMembership } from "./resource-adapter-shape";

type Inputs = WorkspaceFixture & { test_suite?: string; needs_sha256lib?: boolean };
type Resource = { name: string };
type Definition = string | { Utxo?: Resource; Token?: Resource };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type Graph = { Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module } | { Wasm: unknown })[] } };
const digest = (bytes: Buffer) => Bun.CryptoHasher.hash("sha256", bytes, "hex");

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
const workspace = inputs.workspace ?? false;
const isHash = inputs.entry_path === "inputs/require_hash_preimage.star";
assert.equal(inputs.needs_sha256lib ?? false, isHash);
const paths = [inputs.entry_path, ...(inputs.fixture_paths ?? [])];
const sources = [inputs.source, ...(inputs.fixture_sources ?? [])];
assert.equal(paths.length, sources.length);

let snapshotPath: string;
let sourcePaths: string[];
if (workspace) {
  assert.match(inputs.test_suite ?? "", /^[a-z_]+$/);
  const directory = `starstream-to-wasm/tests/multifile/${inputs.test_suite}/`;
  const inventory = Bun.spawnSync(["git", "-C", repository, "ls-tree", "-r", "--name-only", "-z", pin, "--", directory]);
  assert.equal(inventory.exitCode, 0, inventory.stderr.toString());
  sourcePaths = paths.map(path => directory + path);
  assert.deepEqual([...sourcePaths].sort(), inventory.stdout.toString().split("\0").filter(Boolean).sort());
  snapshotPath = `starstream-to-wasm/tests/snapshots/multifile@${inputs.test_suite}.snap`;
} else {
  assert.equal(paths.length, 1);
  assert.ok(isHash || /^[a-z_]+\.star$/.test(inputs.entry_path));
  const originalSource = `starstream-to-wasm/tests/inputs/${basename(inputs.entry_path)}`;
  if (isHash) assert.equal(pinnedFile(originalSource).toString(), "../../../examples/require_hash_preimage.star");
  sourcePaths = [isHash ? "examples/require_hash_preimage.star" : originalSource];
  snapshotPath = `starstream-to-wasm/tests/snapshots/inputs@${basename(inputs.entry_path)}.snap`;
}
const files = Object.fromEntries(sourcePaths.map((path, index) => {
  const bytes = Buffer.from(sources[index]!.$hex, "hex");
  assert.deepEqual(bytes, pinnedFile(path), path);
  return [path, digest(bytes)];
}));

const fixture: WorkspaceFixture = {
  ...inputs, workspace, fixture_paths: [...(inputs.fixture_paths ?? [])], fixture_sources: [...(inputs.fixture_sources ?? [])],
};
if (isHash) {
  const path = "target/wasm32-unknown-unknown/release/sha256lib.wasm";
  const library = Buffer.from(await Bun.file(Bun.env.STARSTREAM_COMPLETION_SHA256LIB ?? join(repository, path)).bytes());
  assert.equal(digest(library), "f008d04cb87b772888c59704e2a64449504f19974fcba1da8af3ee42a7647468");
  fixture.fixture_paths.push(path);
  fixture.fixture_sources.push({ $hex: library.toString("hex") });
}

function archivedContracts() {
  const section = workspace ? basename(inputs.entry_path) : "WIT";
  const portions = pinnedFile(snapshotPath).toString().split(`==== ${section} ====\n`);
  assert.equal(portions.length, 2, snapshotPath);
  const component = portions[1]!.split("\n====")[0]!;
  assert.match(component, /^world root \{/m);
  // The frozen wrapper prints external-link identities as a local WIT extension.
  // The component types needed here use standard WIT and can be decoded after removing those annotations.
  const witSource = component.replace(/^ *@external-id\("(?:[^"\\]|\\.)*"\)\n/gm, "");
  const tool = Bun.spawnSync([Bun.env.WASM_TOOLS ?? "wasm-tools", "component", "wit", "--json"], { stdin: Buffer.from(witSource) });
  assert.equal(tool.exitCode, 0, tool.stderr.toString());
  const wit = JSON.parse(tool.stdout.toString()) as Resolve;
  const world = wit.packages.find(pkg => pkg.name === "root:component")?.worlds.root;
  assert.ok(world !== undefined, snapshotPath);
  const reference = selectedAdapters(wit, world);
  const documented = documentedContracts(reference);
  assert.deepEqual(reference, documented, "Frozen WIT must conform to the documented resource adapter contract");
  return documented;
}

async function nativeAdapters(root: string, entry: string) {
  const directory = workspace ? Bun.env.STARSTREAM_WORKSPACE_IMPORT_NATIVE : Bun.env.STARSTREAM_AGGREGATE_TYPES_NATIVE;
  assert.ok(directory, "Set the pinned native Resolve decoder directory for this source scope");
  const executable = workspace ? workspaceOracle(directory) : singleOracle(directory);
  const { native_revision, observer_source_sha256, binary_sha256 } = await Bun.file(executable + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 },
    await (workspace ? workspaceProvenance : singleProvenance)(directory));
  const result = Bun.spawnSync([executable, ...(workspace ? [root, inputs.entry_path] : [entry])]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const { world, wit } = JSON.parse(result.stdout.toString()) as { world: number; wit: Resolve };
  return selectedAdapters(wit, world);
}

async function checkedApplicability(root: string, entry: string): Promise<ResourceMembership> {
  const ast = workspace ? loadWorkspaceGraph(root) : loadModuleGraph(entry, root);
  const hostWit = inputs.entry_path === "blockheight.star" ? "cardano.wit"
    : inputs.entry_path === "import_public_key.star" ? "ledger.wit" : undefined;
  if (hostWit) {
    const path = `starstream-to-wasm/wit/${hostWit}`;
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, path)).bytes()), pinnedFile(path), path);
  }
  const catalog = workspace ? undefined : await fixtureCatalog(inputs.entry_path);
  const checked = elaborateGraph(ast, catalog) as Graph;
  const { entries, modules } = checked.Modules;
  const owned = new Set([inputs.entry_path]);
  if (workspace) {
    assert.ok(entries.includes(inputs.entry_path));
    const selected = interpretProgram(checked, [], inputs.entry_path);
    assert.equal(selected.class, "finished", selected.reason);
    assert.equal(selected.cells.outcome, "completed");
    const hostModules = selected.cells.host_modules as string[];
    assert.ok(hostModules.includes(inputs.entry_path));
    for (const id of hostModules) owned.add(id);
  } else {
    assert.deepEqual(entries, [inputs.entry_path]);
  }
  const checkedSources = modules.flatMap(node => "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : [])
    .filter(module => owned.has(module.id));
  assert.equal(checkedSources.length, owned.size);

  const resources: ResourceMembership = {};
  for (const { program: { Definitions: { definitions } } } of checkedSources) {
    for (const definition of definitions) {
      if (typeof definition === "string") continue;
      const resource = definition.Utxo ?? definition.Token;
      if (!resource) continue;
      assert.match(resource.name, /^[A-Za-z][A-Za-z0-9_]*$/);
      const name = resource.name.replace(/([a-z0-9])([A-Z])/g, "$1-$2").replaceAll("_", "-").toLowerCase();
      assert.ok(!Object.hasOwn(resources, name), name);
      resources[name] = definition.Utxo ? "utxo" : "token";
    }
  }
  return resources;
}

const mode = Bun.argv[2];
const observation = mode === "--contract" ? { adapters: archivedContracts() }
  : await withWorkspaceFixture(fixture, async (root, entry) => {
    if (mode === "--checked-applicability") return { resources: await checkedApplicability(root, entry) };
    assert.ok(mode === "--native-schema" || mode === "--native-applicability");
    const adapters = await nativeAdapters(root, entry);
    return mode === "--native-schema" ? { adapters } : { resources: membership(adapters) };
  });
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: canonicalJSON({ entry: inputs.entry_path, files, ...observation }),
}, readings: [] }));
