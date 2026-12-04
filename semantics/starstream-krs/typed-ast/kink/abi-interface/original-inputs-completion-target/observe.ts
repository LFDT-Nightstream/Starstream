import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { fixtureCatalog } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/fixture-catalog";
import { canonicalJSON } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath, pinnedFile, provenance, repository } from "./provenance";

const dynamic = "starstream:contract/dynamic-utxo";
type Parameter = { name: string; ty: string };
type CheckedParameter = { Parameter: Parameter } | { Value: Parameter };
type Method = { Method: { name: string; parameters: CheckedParameter[]; result: string } };
type Definition = string | { Abi?: { name: string; methods: Method[] }; Effect?: {
  effect: { Abi: { abi: string; name: string } }; parameters: CheckedParameter[]; result: string;
} };
type CheckedModule = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: {
  entries: string[]; modules: ({ Module: CheckedModule } | { Linked: CheckedModule } | { Wasm: unknown })[];
} };
type Carrier = string | { borrow: "starstream:std/builtin::utxo" };
type Member = { parameters: [string, Carrier][]; results: string[] };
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

function spelling(name: string) {
  assert.match(name, /^[A-Za-z][A-Za-z0-9_]*$/);
  return name.replace(/([a-z])([A-Z])/g, "$1-$2").replaceAll("_", "-").toLowerCase();
}

function scalar(ty: string) {
  assert.match(ty, /^(Bool|[IU](8|16|32|64))$/, `Unsupported explicit ABI import carrier ${ty}`);
  return ty.toLowerCase();
}

function member(parameters: CheckedParameter[], result: string): Member {
  return {
    parameters: parameters.map(parameter => {
      const { name, ty } = "Parameter" in parameter ? parameter.Parameter : parameter.Value;
      return [spelling(name), scalar(ty)];
    }),
    results: result === "Unit" ? [] : [scalar(result)],
  };
}

function addImport(imports: Imports, iface: string, name: string, signature: Member) {
  const members = imports[iface] ??= {};
  assert.ok(!Object.hasOwn(members, name), `Duplicate component import ${iface}/${name}`);
  members[name] = signature;
}

async function checkedImports(root: string, entry: string): Promise<Imports> {
  if (inputs.entry_path === "import_public_key.star") {
    const wit = "starstream-to-wasm/wit/ledger.wit";
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, wit)).bytes()), pinnedFile(wit), wit);
  }
  const catalog = await fixtureCatalog(inputs.entry_path);
  const { Modules: { entries, modules } } = elaborateGraph(loadModuleGraph(entry, root), catalog) as CheckedGraph;
  assert.deepEqual(entries, [inputs.entry_path]);
  const sourceModules = modules.flatMap(node => "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : []);
  assert.equal(sourceModules.length, 1);
  const checked = sourceModules[0];
  assert.ok(checked);
  assert.equal(checked.id, inputs.entry_path);

  const imports: Imports = {};
  for (const definition of checked.program.Definitions.definitions) {
    if (typeof definition === "string") continue;
    if (definition.Abi) {
      for (const { Method: { name, parameters, result } } of definition.Abi.methods) {
        const signature = member(parameters, result);
        signature.parameters.unshift(["self", { borrow: "starstream:std/builtin::utxo" }]);
        addImport(imports, dynamic, spelling(name), signature);
      }
    }
    if (definition.Effect) {
      const { effect, parameters, result } = definition.Effect;
      const { abi, name } = effect.Abi;
      addImport(imports, `starstream:effects/${abi}`, name, member(parameters, result));
    }
  }
  return imports;
}

async function nativeImports(_root: string, entry: string): Promise<Imports> {
  const directory = Bun.env.STARSTREAM_ABI_IMPORT_NATIVE;
  assert.ok(directory, "Set STARSTREAM_ABI_IMPORT_NATIVE to the pinned observer output directory");
  const executable = oraclePath(directory);
  const { native_revision, observer_source_sha256, binary_sha256 } = await Bun.file(executable + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  const result = Bun.spawnSync([executable, entry]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return JSON.parse(result.stdout.toString()) as Imports;
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const imports = await withWorkspaceFixture(fixture, mode === "--native" ? nativeImports : checkedImports);
const source_sha256 = Bun.CryptoHasher.hash("sha256", sourceBytes, "hex");
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON({ source_sha256, imports }) }, readings: [] }));
