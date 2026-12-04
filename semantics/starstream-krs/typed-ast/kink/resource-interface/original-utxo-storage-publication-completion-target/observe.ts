import assert from "node:assert/strict";
import { basename, join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { canonicalJSON } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath, pinnedFile, provenance, repository } from "../../component-exports/original-named-types-completion-target/provenance";

type Field = { name: string; ty: string };
type Resource = { name: string; fields: { Field: Field }[] };
type Definition = string | { Utxo?: Resource };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type Graph = { Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module } | { Wasm: unknown })[] } };
type WitResolve = {
  worlds: { name: string; package: number; exports: Record<string, { interface?: { id: number } }> }[];
  packages: { worlds: Record<string, number> }[];
  interfaces: { name: string | null; package: number; types: Record<string, number> }[];
  types: { name: string | null; owner: { interface?: number } | null; kind: string
    | { record?: { fields: { name: string; type: string | number }[] } } }[];
};
type Declared = { owner: string; fields: [string, string][] };
type Publication = Declared & { interface: string; published: [string, string][] };

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: Pick<WorkspaceFixture, "entry_path" | "source"> & { needs_sha256lib?: boolean };
};
assert.equal(protocol, "kink-implementation/6");
const isHash = inputs.entry_path === "inputs/require_hash_preimage.star";
assert.equal(inputs.needs_sha256lib ?? false, isHash);
assert.ok(isHash || /^(effect_outer_handler|score|token_attach|utxo_(fn|impl_abi|main_fn|nothing|public|storage|types)|yield)\.star$/.test(inputs.entry_path));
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
  assert.match(name, /^_*[A-Za-z]+(?:_[A-Za-z]+)*$/);
  return name.replace(/^_+/, "").replace(/([a-z])([A-Z])/g, "$1-$2").replaceAll("_", "-").toLowerCase();
}

function signedness(ty: string) {
  assert.match(ty, /^[IU](32|64)$/);
  return ty.toLowerCase();
}

function expectedPublication(declared: Declared): Publication {
  return {
    ...declared, interface: spelling(declared.owner),
    published: declared.fields.map(([name, type]) => [spelling(name), `s${type.slice(1)}`]),
  };
}

function checkedStorage(root: string, entry: string): Publication {
  const { Modules: { entries, modules } } = elaborateGraph(loadModuleGraph(entry, root)) as Graph;
  assert.deepEqual(entries, [inputs.entry_path]);
  const sourceModules = modules.flatMap(node => "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : []);
  const [checked] = sourceModules;
  assert.equal(sourceModules.length, 1);
  assert.ok(checked);
  assert.equal(checked.id, inputs.entry_path);
  const resources = checked.program.Definitions.definitions.flatMap(definition =>
    typeof definition !== "string" && definition.Utxo ? [definition.Utxo] : []);
  assert.equal(resources.length, 1);
  const resource = resources[0]!;
  return expectedPublication({
    owner: resource.name,
    fields: resource.fields.map(({ Field: { name, ty } }) => [name, signedness(ty)]),
  });
}

function originalTypedStorage(): Declared {
  const snapshot = pinnedFile(`starstream-to-wasm/tests/snapshots/inputs@${basename(inputs.entry_path)}.snap`).toString();
  assert.ok(snapshot.includes(`\ninput_file: ${sourcePath}\n`));
  const typed = snapshot.split("==== Typed AST ====\n")[1]?.split("\n==== Core WebAssembly ====")[0];
  assert.ok(typed, "Original typed AST section is absent");
  const owners = [...typed.matchAll(/^ {12}TypedUtxoDef \{\n {16}name: Identifier \{\n {20}name: "([A-Za-z]+)",$/gm)];
  assert.equal(owners.length, 1, "Expected one original typed UTXO declaration");
  const fields = [...typed.matchAll(
    /^ {28}TypedUtxoGlobal \{\n {32}name: Identifier \{\n {36}name: "([A-Za-z_]+)",\n {36}span: \d+\.\.\d+,\n {32}\},\n {32}ty: Int\(\n {36}([IU](?:32|64)),\n {32}\),\n {28}\},$/gm,
  )];
  assert.equal(fields.length, (typed.match(/^ {28}TypedUtxoGlobal \{/gm) ?? []).length);
  return { owner: owners[0]![1]!, fields: fields.map(([, name, type]) => [name!, signedness(type!)]) };
}

async function nativeStorage(_root: string, entry: string): Promise<Publication> {
  const declared = expectedPublication(originalTypedStorage());
  const directory = Bun.env.STARSTREAM_AGGREGATE_TYPES_NATIVE;
  assert.ok(directory, "Set STARSTREAM_AGGREGATE_TYPES_NATIVE to the pinned single-file Resolve decoder output directory");
  const executable = oraclePath(directory);
  const { native_revision, observer_source_sha256, binary_sha256 } = await Bun.file(executable + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  const run = Bun.spawnSync([executable, entry]);
  assert.equal(run.exitCode, 0, run.stderr.toString());
  const { world, wit } = JSON.parse(run.stdout.toString()) as { world: number; wit: WitResolve };
  const selected = wit.worlds[world];
  assert.ok(selected);
  assert.equal(selected.name, "root");
  assert.equal(wit.packages[selected.package]?.worlds[selected.name], world);
  const id = selected.exports[declared.interface]?.interface?.id;
  assert.notEqual(id, undefined);
  const owner = wit.interfaces[id!];
  assert.ok(owner);
  assert.equal(owner.package, selected.package);
  assert.equal(owner.name, null);
  const utxo = wit.types[owner.types.utxo!];
  assert.equal(utxo?.kind, "resource");
  assert.equal(utxo?.name, "utxo");
  assert.equal(utxo?.owner?.interface, id);
  const storage = wit.types[owner.types.storage!];
  assert.ok(storage);
  assert.equal(storage.name, "storage");
  assert.equal(storage.owner?.interface, id);
  assert.ok(typeof storage.kind === "object" && storage.kind.record);

  const names = new Set(declared.published.map(([name]) => name));
  assert.equal(names.size, declared.published.length);
  const published: Publication["published"] = [];
  for (const { name, type } of storage.kind.record.fields) {
    assert.ok(type === "s32" || type === "s64", name);
    if (names.has(name)) published.push([name, type]);
    else assert.match(name, /^yield(?:[1-9]\d*(?:-v[1-9]\d*)?)?$/, "Unexpected extra storage field");
  }
  assert.deepEqual(published, declared.published, "Native publication disagrees with its original typed declarations");
  return { ...declared, published };
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const storage = await withWorkspaceFixture(fixture, mode === "--native" ? nativeStorage : checkedStorage);
const source_sha256 = Bun.CryptoHasher.hash("sha256", source, "hex");
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON({ source_sha256, ...storage }) }, readings: [] }));
