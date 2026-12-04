import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../../syntax/module-graph";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../../typecheck/run";
import { fixtureCatalog } from "../../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/fixture-catalog";
import { canonicalJSON } from "../../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath, pinnedFile, provenance, repository } from "./provenance";

type Description = "Anonymous" | { Named: { value: string } };
type Definition = string | { Test?: { description: Description } };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = {
  Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module } | { Wasm: unknown })[] };
};
type Signature = { label: string; parameters: number; results: number };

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
const sourceBytes = pinnedFile(source);
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), sourceBytes, source);

const fixture: WorkspaceFixture = { ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] };
if (isHash) {
  const path = "target/wasm32-unknown-unknown/release/sha256lib.wasm";
  const binary = Buffer.from(await Bun.file(Bun.env.STARSTREAM_COMPLETION_SHA256LIB ?? join(repository, path)).bytes());
  assert.equal(Bun.CryptoHasher.hash("sha256", binary, "hex"),
    "f008d04cb87b772888c59704e2a64449504f19974fcba1da8af3ee42a7647468");
  fixture.fixture_paths.push(path);
  fixture.fixture_sources.push({ $hex: binary.toString("hex") });
}

async function checkedTests(root: string, entry: string): Promise<Signature[]> {
  if (inputs.entry_path === "import_public_key.star") {
    const wit = "starstream-to-wasm/wit/ledger.wit";
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, wit)).bytes()), pinnedFile(wit), wit);
  }
  const { Modules: { entries, modules } } = elaborateGraph(loadModuleGraph(entry, root), await fixtureCatalog(inputs.entry_path)) as CheckedGraph;
  assert.deepEqual(entries, [inputs.entry_path]);
  const sourceModules = modules.flatMap(node => "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : []);
  assert.equal(sourceModules.length, 1);
  const module = sourceModules[0];
  assert.ok(module);
  assert.equal(module.id, inputs.entry_path);
  return module.program.Definitions.definitions.flatMap(definition => {
    if (typeof definition === "string" || !definition.Test) return [];
    const { description } = definition.Test;
    const label = description === "Anonymous" ? "" : description.Named.value;
    return [{ label, parameters: 0, results: 0 }];
  });
}

async function nativeTests(_root: string, entry: string): Promise<Signature[]> {
  const directory = Bun.env.STARSTREAM_SINGLE_FILE_TEST_EXPORT_NATIVE;
  assert.ok(directory, "Set STARSTREAM_SINGLE_FILE_TEST_EXPORT_NATIVE to the pinned observer output directory");
  const executable = oraclePath(directory);
  const { native_revision, observer_source_sha256, binary_sha256 } = await Bun.file(executable + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  const result = Bun.spawnSync([executable, entry]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return JSON.parse(result.stdout.toString()) as Signature[];
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const tests = await withWorkspaceFixture(fixture, mode === "--native" ? nativeTests : checkedTests);
tests.sort((left, right) => left.label.localeCompare(right.label, "en-US")
  || left.parameters - right.parameters || left.results - right.results);
const source_sha256 = Bun.CryptoHasher.hash("sha256", sourceBytes, "hex");
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON({ source_sha256, tests }) }, readings: [] }));
