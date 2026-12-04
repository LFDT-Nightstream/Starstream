import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { fixtureCatalog } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/fixture-catalog";
import { canonicalJSON, type ValueType } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath, pinnedFile, provenance, repository } from "./provenance";
import { namedWitShapes, type Shape, type WitResolve } from "./wit-shapes";

type Definition = string | { Aggregate?: { name: string; shape: ValueType } };
type CheckedModule = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = {
  Modules: { entries: string[]; modules: ({ Module: CheckedModule } | { Linked: CheckedModule } | { Wasm: unknown })[] };
};
type Snapshot = { declared: Record<string, Shape>; published: Record<string, Shape> };
type Mode = "declared" | "published";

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
const path = isHash ? "examples/require_hash_preimage.star" : `starstream-to-wasm/tests/inputs/${inputs.entry_path}`;
const source = pinnedFile(path);
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), source, path);

const fixture: WorkspaceFixture = { ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] };
if (isHash) {
  const path = "target/wasm32-unknown-unknown/release/sha256lib.wasm";
  const binary = Buffer.from(await Bun.file(Bun.env.STARSTREAM_COMPLETION_SHA256LIB ?? join(repository, path)).bytes());
  assert.equal(Bun.CryptoHasher.hash("sha256", binary, "hex"),
    "f008d04cb87b772888c59704e2a64449504f19974fcba1da8af3ee42a7647468");
  fixture.fixture_paths.push(path);
  fixture.fixture_sources.push({ $hex: binary.toString("hex") });
}

function label(name: string, mode: Mode) {
  if (mode === "declared") return name;
  assert.match(name, /^[A-Za-z][A-Za-z0-9_]*$/);
  return name.replace(/([a-z])([A-Z])/g, "$1-$2").replaceAll("_", "-").toLowerCase();
}

function checkedShape(ty: ValueType, mode: Mode): Shape | null {
  if (ty === "Unit") return null;
  if (typeof ty === "string") {
    assert.match(ty, /^(Bool|[IU](8|16|32|64))$/, `Unsupported original checked carrier ${ty}`);
    return ty.toLowerCase();
  }
  if ("Record" in ty) return { record: ty.Record.fields.map(({ Named }) => [
    label(Named.name, mode), requiredShape(Named.ty, mode),
  ]) };
  if ("Tuple" in ty) {
    const tuple: Shape[] = [];
    for (let rest = ty.Tuple.members; rest !== "End"; rest = rest.More.rest) {
      tuple.push(requiredShape(rest.More.head, mode));
    }
    return { tuple };
  }
  assert.ok("Enum" in ty, "Expected an original checked aggregate shape");
  if (ty.Enum.representation === "Option") {
    const some = ty.Enum.variants.find(({ Case }) => Case.name === "Some")?.Case.payload;
    assert.ok(some && typeof some === "object" && "Tuple" in some);
    const { members } = some.Tuple;
    assert.ok(members !== "End" && members.More.rest === "End");
    return { option: requiredShape(members.More.head, mode) };
  }
  assert.equal(ty.Enum.representation, "Variant");
  return { variant: ty.Enum.variants.map(({ Case: arm }) => {
    let payload = checkedShape(arm.payload, mode);
    // A named record payload keeps its positions, but its WIT carrier is a tuple.
    if (mode === "published" && payload && typeof payload === "object" && "record" in payload) {
      payload = { tuple: payload.record.map(([, shape]) => shape) };
    }
    return [label(arm.name, mode), payload];
  }) };
}

function requiredShape(ty: ValueType, mode: Mode): Shape {
  const shape = checkedShape(ty, mode);
  assert.ok(shape, "Expected a non-unit aggregate field");
  return shape;
}

async function checkedAggregates(root: string, entry: string): Promise<Snapshot> {
  if (inputs.entry_path === "import_public_key.star") {
    const wit = "starstream-to-wasm/wit/ledger.wit";
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, wit)).bytes()), pinnedFile(wit), wit);
  }
  const { Modules: { entries, modules } } =
    elaborateGraph(loadModuleGraph(entry, root), await fixtureCatalog(inputs.entry_path)) as CheckedGraph;
  assert.deepEqual(entries, [inputs.entry_path]);
  const sources = modules.flatMap(node => "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : []);
  assert.equal(sources.length, 1);
  const checked = sources[0];
  assert.ok(checked);
  assert.equal(checked.id, inputs.entry_path);
  const declared: Snapshot["declared"] = {};
  const published: Snapshot["published"] = {};
  for (const definition of checked.program.Definitions.definitions) {
    if (typeof definition === "string" || !definition.Aggregate) continue;
    const { name, shape } = definition.Aggregate;
    declared[name] = requiredShape(shape, "declared");
    const publishedName = label(name, "published");
    assert.ok(!Object.hasOwn(published, publishedName));
    published[publishedName] = requiredShape(shape, "published");
  }
  return { declared, published };
}

async function nativeAggregates(_root: string, entry: string): Promise<Snapshot> {
  const directory = Bun.env.STARSTREAM_AGGREGATE_TYPES_NATIVE;
  assert.ok(directory, "Set STARSTREAM_AGGREGATE_TYPES_NATIVE to the pinned observer output directory");
  const executable = oraclePath(directory);
  const { native_revision, observer_source_sha256, binary_sha256 } = await Bun.file(executable + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await provenance(directory));
  const result = Bun.spawnSync([executable, entry]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const { declared, world, wit } = JSON.parse(result.stdout.toString()) as { declared: Snapshot["declared"]; world: number; wit: WitResolve };
  return { declared, published: namedWitShapes(wit, world) };
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const observation = await withWorkspaceFixture(fixture, mode === "--native" ? nativeAggregates : checkedAggregates);
const source_sha256 = Bun.CryptoHasher.hash("sha256", source, "hex");
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON({ source_sha256, ...observation }) }, readings: [] }));
