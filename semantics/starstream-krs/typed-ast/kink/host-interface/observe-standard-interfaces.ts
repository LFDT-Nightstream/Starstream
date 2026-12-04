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
import { builtin, context, declaredInterface, selectedInterfaces, standardOwners, type Resolve } from "./standard-interface-shape";

type Inputs = WorkspaceFixture & { test_suite?: string; needs_sha256lib?: boolean };
type Definition = string | { Utxo?: unknown };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type Graph = { Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module } | { Wasm: unknown })[] } };

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: Inputs;
};
assert.equal(protocol, "kink-implementation/6");
const isWorkspace = inputs.workspace ?? false;
const isHash = inputs.entry_path === "inputs/require_hash_preimage.star";
assert.equal(inputs.needs_sha256lib ?? false, isHash);
const paths = [inputs.entry_path, ...(inputs.fixture_paths ?? [])];
const sources = [inputs.source, ...(inputs.fixture_sources ?? [])];
assert.equal(paths.length, sources.length);

let snapshotPath: string;
let sourcePaths: string[];
if (isWorkspace) {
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
  if (isHash) {
    assert.equal(pinnedFile("starstream-to-wasm/tests/inputs/require_hash_preimage.star").toString(),
      "../../../examples/require_hash_preimage.star");
  }
  sourcePaths = [isHash ? "examples/require_hash_preimage.star" : `starstream-to-wasm/tests/inputs/${inputs.entry_path}`];
  snapshotPath = `starstream-to-wasm/tests/snapshots/inputs@${basename(inputs.entry_path)}.snap`;
}
const files = Object.fromEntries(sourcePaths.map((path, index) => {
  const bytes = Buffer.from(sources[index]!.$hex, "hex");
  assert.deepEqual(bytes, pinnedFile(path), path);
  return [path, Bun.CryptoHasher.hash("sha256", bytes, "hex")];
}));
const fixture: WorkspaceFixture = {
  ...inputs, workspace: isWorkspace, fixture_paths: [...(inputs.fixture_paths ?? [])],
  fixture_sources: [...(inputs.fixture_sources ?? [])],
};
if (isHash) {
  const path = "target/wasm32-unknown-unknown/release/sha256lib.wasm";
  const library = Buffer.from(await Bun.file(Bun.env.STARSTREAM_COMPLETION_SHA256LIB ?? join(repository, path)).bytes());
  assert.equal(Bun.CryptoHasher.hash("sha256", library, "hex"),
    "f008d04cb87b772888c59704e2a64449504f19974fcba1da8af3ee42a7647468");
  fixture.fixture_paths.push(path);
  fixture.fixture_sources.push({ $hex: library.toString("hex") });
}

function standardFromOriginalSnapshot() {
  const snapshot = pinnedFile(snapshotPath).toString();
  const section = isWorkspace ? basename(inputs.entry_path) : "WIT";
  const portions = snapshot.split(`==== ${section} ====\n`);
  assert.equal(portions.length, 2, snapshotPath);
  const component = portions[1]!.split("\n====")[0]!;
  const world = component.match(/^world root \{\n([\s\S]*?)^\}/m)?.[1];
  assert.ok(world, snapshotPath);
  const present = [...world.matchAll(/^  import (starstream:std\/(?:builtin|utxo-context));$/gm)].map(([, name]) => name);
  assert.ok(present.includes(builtin), snapshotPath);
  return standardOwners.filter(owner => present.includes(owner));
}

function sourceSchema() {
  return Object.fromEntries(standardFromOriginalSnapshot().map(owner => {
    const name = owner.split("/")[1];
    const path = `starstream-to-wasm/wit/${name}.wit`;
    const wit = Bun.spawnSync([Bun.env.WASM_TOOLS ?? "wasm-tools", "component", "wit", "--json"],
      { stdin: pinnedFile(path) });
    assert.equal(wit.exitCode, 0, wit.stderr.toString());
    return [owner, declaredInterface(JSON.parse(wit.stdout.toString()) as Resolve, owner)];
  }));
}

async function nativeImports(root: string, entry: string) {
  const directory = isWorkspace ? Bun.env.STARSTREAM_WORKSPACE_IMPORT_NATIVE : Bun.env.STARSTREAM_AGGREGATE_TYPES_NATIVE;
  assert.ok(directory, "Set the pinned native Resolve decoder directory for this source scope");
  const executable = isWorkspace ? workspaceOracle(directory) : singleOracle(directory);
  const { native_revision, observer_source_sha256, binary_sha256 } = await Bun.file(executable + ".provenance.json").json();
  const provenance = isWorkspace ? workspaceProvenance : singleProvenance;
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  const args = isWorkspace ? [root, inputs.entry_path] : [entry];
  const native = Bun.spawnSync([executable, ...args]);
  assert.equal(native.exitCode, 0, native.stderr.toString());
  const { world, wit } = JSON.parse(native.stdout.toString()) as { world: number; wit: Resolve };
  return selectedInterfaces(wit, world);
}

async function checkedApplicability(root: string, entry: string) {
  const ast = isWorkspace ? loadWorkspaceGraph(root) : loadModuleGraph(entry, root);
  const hostWit = inputs.entry_path === "blockheight.star" ? "cardano.wit"
    : inputs.entry_path === "import_public_key.star" ? "ledger.wit" : undefined;
  if (hostWit) {
    const path = `starstream-to-wasm/wit/${hostWit}`;
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, path)).bytes()), pinnedFile(path), path);
  }
  const catalog = isWorkspace ? undefined : await fixtureCatalog(inputs.entry_path);
  const checked = elaborateGraph(ast, catalog) as Graph;
  const { entries, modules } = checked.Modules;
  assert.ok(entries.includes(inputs.entry_path));
  const owned = new Set([inputs.entry_path]);
  if (isWorkspace) {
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
  const contextApplies = checkedSources.some(({ program: { Definitions: { definitions } } }) =>
    definitions.some(definition => typeof definition !== "string" && definition.Utxo !== undefined));
  return { interfaces: contextApplies ? [builtin, context] : [builtin] };
}

const mode = Bun.argv[2];
const observation = mode === "--wit" ? { interfaces: sourceSchema() }
  : await withWorkspaceFixture(fixture, async (root, entry) => {
    if (mode === "--checked-applicability") return checkedApplicability(root, entry);
    assert.ok(mode === "--native-schema" || mode === "--native-applicability");
    const imports = await nativeImports(root, entry);
    return { interfaces: mode === "--native-schema" ? imports : Object.keys(imports).sort() };
  });
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: canonicalJSON({ entry: inputs.entry_path, files, ...observation }),
}, readings: [] }));
