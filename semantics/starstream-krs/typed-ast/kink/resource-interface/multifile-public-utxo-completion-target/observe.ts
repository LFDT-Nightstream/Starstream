import assert from "node:assert/strict";
import { join } from "node:path";
import { loadWorkspaceGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { canonicalJSON } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath, pin, provenance, repository } from "./provenance";

type Declaration = { Declared: { module: string; kind: string; name: string } };
type Constructor = { name: string; parameters: { Parameter: { name: string; ty: string } }[] };
type Owner = [string, string];
type Resource = { name: string; fields: { Field: { name: string; ty: string } }[];
  parts: { Constructor?: Constructor }[] };
type ConstructorCall = { callee: { Constructor: { declaration: Declaration } };
  result: { Resource: { declaration: Declaration } }; arguments: unknown[] };
type Script = { name: string; body: { Tail: { value: { MethodCall: { receiver: { Call: ConstructorCall } } } } } };
type Definition = string | { Utxo?: Resource; Script?: Script };
type Module = { id: string; imports: Record<string, string>; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module })[] } };
type Semantic = { owner: Owner; constructors: { name: string; parameters: [string, string][]; owner: Owner }[];
  declared_storage: [string, string][] };

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace, true);
assert.equal(inputs.entry_path, "main.star");
assert.deepEqual(inputs.fixture_paths, ["counter.star"]);
assert.equal(inputs.fixture_sources.length, 1);
for (const [path, source] of [
  [inputs.entry_path, inputs.source],
  [inputs.fixture_paths[0]!, inputs.fixture_sources[0]!],
] as const) {
  const target = `starstream-to-wasm/tests/multifile/public_utxo/${path}`;
  const original = Bun.spawnSync(["git", "show", `${pin}:${target}`], { cwd: repository });
  assert.equal(original.exitCode, 0, original.stderr.toString());
  assert.deepEqual(Buffer.from(source.$hex, "hex"), original.stdout, target);
}

function scalar(type: string) {
  assert.match(type, /^(Bool|[IU](8|16|32|64))$/, `Unsupported scalar carrier ${type}`);
  return type.toLowerCase();
}

function checkedSemantic(root: string): Semantic {
  const { Modules: { entries, modules } } = elaborateGraph(loadWorkspaceGraph(root)) as CheckedGraph;
  assert.deepEqual(entries, [inputs.entry_path]);
  const byId = new Map(modules.map(node => {
    const module = "Module" in node ? node.Module : node.Linked;
    return [module.id, module] as const;
  }));
  const entry = byId.get(inputs.entry_path);
  assert.ok(entry);
  const run = entry.program.Definitions.definitions
    .flatMap(def => typeof def !== "string" && def.Script?.name === "run" ? [def.Script] : []);
  assert.equal(run.length, 1);
  const call = run[0]!.body.Tail.value.MethodCall.receiver.Call;
  const concrete = call.result.Resource.declaration.Declared;
  assert.equal(concrete.kind, "Utxo");
  assert.ok(Object.values(entry.imports).includes(concrete.module));
  const provider = byId.get(concrete.module);
  assert.ok(provider);
  const resources = provider.program.Definitions.definitions
    .flatMap(def => typeof def !== "string" && def.Utxo ? [def.Utxo] : []);
  assert.equal(resources.length, 1);
  const resource = resources[0]!;
  assert.equal(resource.name, concrete.name);
  const owner: Owner = [provider.id, resource.name];
  const constructors = resource.parts.flatMap(({ Constructor }) => Constructor ? [{
    name: Constructor.name,
    parameters: Constructor.parameters.map(({ Parameter }) => [Parameter.name, scalar(Parameter.ty)] as [string, string]),
    owner,
  }] : []);
  const resolved = call.callee.Constructor.declaration.Declared;
  assert.equal(resolved.kind, "Constructor");
  assert.equal(resolved.module, provider.id);
  assert.ok(constructors.some(({ name, parameters }) =>
    resolved.name === `${resource.name}::${name}` && parameters.length === call.arguments.length));
  const declared_storage = resource.fields.map(({ Field }) => [Field.name, scalar(Field.ty)] as [string, string]);
  return { owner, constructors, declared_storage };
}

async function nativeSemantic(root: string): Promise<Semantic> {
  const directory = Bun.env.STARSTREAM_PUBLIC_UTXO_INTERFACE_NATIVE;
  assert.ok(directory, "Set STARSTREAM_PUBLIC_UTXO_INTERFACE_NATIVE to the pinned observer output directory");
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), await provenance(directory));
  const native = Bun.spawnSync([oraclePath(directory), root, inputs.entry_path, inputs.fixture_paths[0]!]);
  assert.equal(native.exitCode, 0, native.stderr.toString());
  return (JSON.parse(native.stdout.toString()) as { semantic: Semantic }).semantic;
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const semantic = await withWorkspaceFixture(inputs, mode === "--native" ? nativeSemantic : checkedSemantic);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(semantic) }, readings: [] }));
