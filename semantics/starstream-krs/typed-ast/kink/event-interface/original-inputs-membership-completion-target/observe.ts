import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { fixtureCatalog } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/fixture-catalog";
import { canonicalJSON } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { type CheckedEvent, componentEventName, eventIdentity } from "../../../event";
import { oraclePath, pinnedFile, provenance, repository } from "../../component-exports/original-named-types-completion-target/provenance";

type Parameter = { Parameter: { name: string; ty: string } };
type Definition = string | { Event?: CheckedEvent<Parameter>["Event"] };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type Graph = { Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module } | { Wasm: unknown })[] } };
type WitFunction = {
  name: string; kind: string; params: { name: string; type: string | number }[]; result?: string | number;
};
type WitResolve = {
  worlds: { name: string; package: number; imports: Record<string, { interface?: { id: number } }> }[];
  packages: { name: string; worlds: Record<string, number>; interfaces: Record<string, number> }[];
  interfaces: { name: string; package: number; types: Record<string, number>; functions: Record<string, WitFunction> }[];
};
type Signature = { parameters: [string, string][]; result: "unit" };
type Imports = Record<string, Record<string, Signature>>;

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

function checkedScalar(ty: string) {
  assert.match(ty, /^(Bool|[IU](8|16|32|64))$/, `Expected an original event scalar, got ${ty}`);
  return ty.toLowerCase();
}

function witScalar(ty: string | number) {
  assert.ok(typeof ty === "string");
  assert.match(ty, /^(bool|[su](8|16|32|64))$/, `Expected an original WIT event scalar, got ${ty}`);
  return ty.replace(/^s/, "i");
}

function parameterLabel(name: string) {
  assert.match(name, /^[a-z]+(?:_[a-z]+)*$/, "Original parameter labels use lowercase ASCII words");
  return name.replaceAll("_", "-");
}

function add(imports: Imports, iface: string, name: string, parameters: [string, string][]) {
  const members = imports[iface] ??= {};
  assert.ok(!Object.hasOwn(members, name), `Duplicate event ${iface}/${name}`);
  members[name] = { parameters, result: "unit" };
}

async function checkedEvents(root: string, entry: string): Promise<Imports> {
  const hostFixture = inputs.entry_path === "blockheight.star" ? "cardano.wit"
    : inputs.entry_path === "import_public_key.star" ? "ledger.wit" : undefined;
  if (hostFixture) {
    const path = `starstream-to-wasm/wit/${hostFixture}`;
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, path)).bytes()), pinnedFile(path), path);
  }
  const { Modules: { entries, modules } } =
    elaborateGraph(loadModuleGraph(entry, root), await fixtureCatalog(inputs.entry_path)) as Graph;
  assert.deepEqual(entries, [inputs.entry_path]);
  const sources = modules.flatMap(node => "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : []);
  const [checked] = sources;
  assert.equal(sources.length, 1);
  assert.ok(checked);
  assert.equal(checked.id, inputs.entry_path);

  const imports: Imports = {};
  for (const definition of checked.program.Definitions.definitions) {
    if (typeof definition === "string" || !definition.Event) continue;
    const { declaration, parameters } = definition.Event;
    assert.equal(eventIdentity(declaration).module, inputs.entry_path);
    const { abi, name } = componentEventName(declaration);
    add(imports, `starstream:events/${abi}`, name,
      parameters.map(({ Parameter }) => [parameterLabel(Parameter.name), checkedScalar(Parameter.ty)]));
  }
  return imports;
}

async function nativeEvents(_root: string, entry: string): Promise<Imports> {
  const directory = Bun.env.STARSTREAM_AGGREGATE_TYPES_NATIVE;
  assert.ok(directory, "Set STARSTREAM_AGGREGATE_TYPES_NATIVE to the pinned single-file Resolve decoder output directory");
  const executable = oraclePath(directory);
  const { native_revision, observer_source_sha256, binary_sha256 } = await Bun.file(executable + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  const native = Bun.spawnSync([executable, entry]);
  assert.equal(native.exitCode, 0, native.stderr.toString());
  const { world, wit } = JSON.parse(native.stdout.toString()) as { world: number; wit: WitResolve };
  const selected = wit.worlds[world];
  assert.ok(selected);
  assert.equal(selected.name, "root");
  assert.equal(wit.packages[selected.package]?.worlds[selected.name], world);

  const imports: Imports = {};
  for (const item of Object.values(selected.imports)) {
    if (!item.interface) continue;
    const { id } = item.interface;
    const iface = wit.interfaces[id];
    assert.ok(iface, id);
    const pkg = wit.packages[iface.package];
    assert.ok(pkg, id);
    if (pkg.name !== "starstream:events") continue;
    assert.equal(pkg.interfaces[iface.name], id);
    assert.deepEqual(iface.types, {});
    const owner = `${pkg.name}/${iface.name}`;
    assert.ok(!Object.hasOwn(imports, owner), owner);
    imports[owner] = {};
    for (const [name, fn] of Object.entries(iface.functions)) {
      assert.equal(name, fn.name);
      assert.equal(fn.kind, "freestanding");
      assert.equal(fn.result, undefined);
      add(imports, owner, name, fn.params.map(({ name, type }) => [name, witScalar(type)]));
    }
  }
  return imports;
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const imports = await withWorkspaceFixture(fixture, mode === "--native" ? nativeEvents : checkedEvents);
const source_sha256 = Bun.CryptoHasher.hash("sha256", source, "hex");
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON({ source_sha256, imports }) }, readings: [] }));
