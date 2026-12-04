import assert from "node:assert/strict";
import { join } from "node:path";
import { runDefinition } from "../../../../krs-run";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../../typecheck/run";
import { canonicalJSON, checkedScripts, type ValueType } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { ledgerRuntimeBindings } from "../../../../../starstream-ledger-krs/wit-bindings";
import { oraclePath, pin, provenance, repository } from "./provenance";

type Declaration = { Declared: { module: string; kind: string; name: string } };
type Plan = { Ready: { exports: { Export: { declaration: Declaration; spelling: string } }[] } };
type CheckedModule = { id: string; program: unknown };
type CheckedGraph = { Modules: { entries: string[]; modules: ({ Module: CheckedModule } | { Linked: CheckedModule } | { Wasm: unknown })[] } };
type Side = "borrow" | "own";
type Shape = string | { handle: { owner: string; ownership: Side } } | { record: [string, Shape][] }
  | { tuple: Shape[] } | { option: Shape } | { result: { ok: Shape | null; err: Shape | null } }
  | { variant: [string, Shape | null][] };
type Signature = { name: string; parameters: [string, Shape][]; results: Shape[] };

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: Pick<WorkspaceFixture, "entry_path" | "source"> & { needs_sha256lib?: boolean };
};
assert.equal(protocol, "kink-implementation/6");
const isHash = inputs.entry_path === "inputs/require_hash_preimage.star";
assert.equal(inputs.needs_sha256lib ?? false, isHash);
assert.ok(isHash || /^[a-z_]+\.star$/.test(inputs.entry_path));
function original(path: string): Buffer {
  const show = Bun.spawnSync(["git", "show", `${pin}:${path}`], { cwd: repository });
  assert.equal(show.exitCode, 0, show.stderr.toString());
  return show.stdout;
}

if (isHash) {
  assert.equal(original("starstream-to-wasm/tests/inputs/require_hash_preimage.star").toString(),
    "../../../examples/require_hash_preimage.star");
}
const sourcePath = isHash ? "examples/require_hash_preimage.star" : `starstream-to-wasm/tests/inputs/${inputs.entry_path}`;
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), original(sourcePath));

const fixture: WorkspaceFixture = { ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] };
if (isHash) {
  const library = "target/wasm32-unknown-unknown/release/sha256lib.wasm";
  const dependency = Buffer.from(await Bun.file(Bun.env.STARSTREAM_COMPLETION_SHA256LIB ?? join(repository, library)).bytes());
  const hash = new Bun.CryptoHasher("sha256").update(dependency).digest("hex");
  assert.equal(hash, "f008d04cb87b772888c59704e2a64449504f19974fcba1da8af3ee42a7647468",
    "Expected the compiled SHA-256 library from the completion-target native census");
  fixture.fixture_paths.push(library);
  fixture.fixture_sources.push({ $hex: dependency.toString("hex") });
}

function spelling(name: string) {
  assert.match(name, /^[A-Za-z][A-Za-z0-9_]*$/);
  return name.replace(/([a-z])([A-Z])/g, "$1-$2").replaceAll("_", "-").toLowerCase();
}

function handle(owner: string, ownership: Side): Shape {
  return { handle: { owner, ownership } };
}

function nominal(declaration: Declaration, kind: "Utxo" | "Token", side: Side): Shape {
  const { module, kind: actual, name } = declaration.Declared;
  assert.equal(actual, kind);
  assert.equal(module, inputs.entry_path, "Expected a resource declared in the selected source");
  return handle(`starstream:self/${spelling(name)}::${kind.toLowerCase()}`, side);
}

function componentShape(ty: ValueType, side: Side): Shape | null {
  if (ty === "Unit") return null;
  if (typeof ty === "string") {
    if (ty === "AnyUtxo") return handle("starstream:std/builtin::utxo", side);
    if (ty === "AnyToken") return handle("starstream:std/builtin::token", side);
    assert.match(ty, /^(Bool|[IU](8|16|32|64))$/, `Unsupported scalar carrier ${ty}`);
    return ty.toLowerCase();
  }
  if ("Resource" in ty) return nominal(ty.Resource.declaration, "Utxo", side);
  if ("ConcreteToken" in ty) return nominal(ty.ConcreteToken.declaration, "Token", side);
  if ("Record" in ty) return { record: ty.Record.fields.flatMap(({ Named }) => {
    const field = componentShape(Named.ty, "borrow");
    return field === null ? [] : [[spelling(Named.name), field]];
  }) };
  if ("Tuple" in ty) {
    const tuple: Shape[] = [];
    for (let rest = ty.Tuple.members; rest !== "End"; rest = rest.More.rest) {
      const member = componentShape(rest.More.head, "borrow");
      if (member !== null) tuple.push(member);
    }
    return tuple.length ? { tuple } : null;
  }
  if ("Enum" in ty) {
    const { representation, variants } = ty.Enum;
    if (representation === "Variant") return {
      variant: variants.map(({ Case }) => [spelling(Case.name), componentShape(Case.payload, "borrow")]),
    };
    const payload = (value: ValueType) => {
      if (value === "Unit") return null;
      assert.ok(typeof value === "object" && "Tuple" in value);
      const { members } = value.Tuple;
      assert.ok(members !== "End" && members.More.rest === "End");
      const shape = componentShape(members.More.head, "borrow");
      assert.notEqual(shape, null);
      return shape;
    };
    assert.equal(variants.length, 2);
    const [first, second] = variants.map(({ Case }) => Case.payload);
    if (representation === "Result") return { result: { ok: payload(first!), err: payload(second!) } };
    assert.equal(first, "Unit");
    const option = payload(second!);
    assert.ok(option !== null);
    return { option };
  }
  throw Error(`Unsupported checked component shape ${JSON.stringify(ty)}`);
}

async function checked(root: string, entry: string): Promise<Signature[]> {
  let catalog;
  if (inputs.entry_path === "import_public_key.star") {
    const wit = "starstream-to-wasm/wit/ledger.wit";
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, wit)).bytes()), original(wit));
    catalog = { $map: Object.entries(ledgerRuntimeBindings()).map(([name, signature]) => [
      name, "Type" in signature ? {
        $ctor: { "starstream_typed_ast::host::Signature::Type": [
          signature.Type.interface, signature.Type.name, signature.Type.ty,
        ] },
      } : signature,
    ]) };
  }
  const end = checkGraph(loadModuleGraph(entry, root), catalog);
  assert.equal(end.class, "finished", end.reason);
  assert.equal(end.cells.outcome, "completed");
  const { Modules: { entries, modules } } = end.cells.typed_module_graph as CheckedGraph;
  assert.deepEqual(entries, [inputs.entry_path]);
  const owner = modules.flatMap(node => "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : [])
    .find(module => module.id === inputs.entry_path);
  assert.ok(owner);
  const path = join(root, "component-plan.json");
  await Bun.write(path, JSON.stringify({ inputs: { PGM: "Plan", MODULE_ID: owner.id, CHECKED: owner.program } }));
  const planned = runDefinition("starstream-typed-ast", "component-interface", "--case", path);
  assert.equal(planned.class, "finished");
  assert.equal(planned.cells.outcome, "completed");
  const candidates = (planned.cells.plan as Plan).Ready.exports;
  const declarations = checkedScripts(end as Parameters<typeof checkedScripts>[0]);
  assert.equal(candidates.length, declarations.length);
  return candidates.map(({ Export: { declaration: { Declared }, spelling: name } }) => {
    assert.equal(Declared.kind, "Coordinator");
    assert.equal(Declared.module, owner.id);
    const declaration = declarations.find(script => script.name === Declared.name);
    assert.ok(declaration, "Missing checked declaration for a planned export");
    const parameters = declaration.parameters.flatMap(parameter => {
      if ("Resource" in parameter) {
        return [[spelling(parameter.Resource.name), nominal(parameter.Resource.declaration, "Utxo", "borrow")] as [string, Shape]];
      }
      const { name, ty } = "Value" in parameter ? parameter.Value : parameter.Parameter;
      const shape = componentShape(ty, "borrow");
      return shape === null ? [] : [[spelling(name), shape] as [string, Shape]];
    });
    const result = componentShape(declaration.result, "own");
    return { name, parameters, results: result === null ? [] : [result] };
  });
}

async function native(_root: string, entry: string): Promise<Signature[]> {
  const directory = Bun.env.STARSTREAM_STRUCTURED_EXPORT_NATIVE;
  assert.ok(directory, "Set STARSTREAM_STRUCTURED_EXPORT_NATIVE to the pinned observer directory");
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), await provenance(directory));
  const result = Bun.spawnSync([oraclePath(directory), entry]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return JSON.parse(result.stdout.toString()) as Signature[];
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const signatures = await withWorkspaceFixture(fixture, mode === "--native" ? native : checked);
signatures.sort((left, right) => left.name.localeCompare(right.name));
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(signatures) }, readings: [] }));
