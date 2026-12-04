import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { canonicalJSON } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { oraclePath, pin, provenance, repository } from "./provenance";

type Data = { name: string; ty: string };
type Member = { name: string; kind: string; parameters: ({ Parameter: Data } | { Value: Data })[]; result: string };
type Token = { name: string; fields: { Field: Data & { indexed: boolean } }[]; members: { Member: Member }[] };
type Definition = string | { Token?: Token };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: { modules: ({ Module: Module } | { Linked: Module })[] } };
type Callback = { role: string; parameters: [string, string][]; results: string[] };
type Semantic = { owner: [string, string]; callbacks: Record<string, Callback>; declared_storage: [string, string, boolean][] };

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace ?? false, false);
assert.deepEqual(inputs.fixture_paths ?? [], []);
assert.deepEqual(inputs.fixture_sources ?? [], []);
assert.match(inputs.entry_path, /^token_(attach|mint|mint_burn)\.star$/);
const original = Bun.spawnSync(["git", "show",
  `${pin}:starstream-to-wasm/tests/inputs/${inputs.entry_path}`], { cwd: repository });
assert.equal(original.exitCode, 0, original.stderr.toString());
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), original.stdout, inputs.entry_path);

function carrier(ty: string) {
  if (ty === "AnyUtxo") return "utxo";
  assert.match(ty, /^(Bool|[IU](8|16|32|64))$/, `Unsupported explicit carrier ${ty}`);
  return ty.toLowerCase();
}

function checkedSemantic(root: string, entry: string): Semantic {
  const graph = elaborateGraph(loadModuleGraph(entry, root)) as CheckedGraph;
  const modules = graph.Modules.modules.map(node => "Module" in node ? node.Module : node.Linked);
  const module = modules.find(module => module.id === inputs.entry_path);
  assert.ok(module);
  const tokens = module.program.Definitions.definitions.flatMap(definition =>
    typeof definition !== "string" && definition.Token ? [definition.Token] : []);
  assert.equal(tokens.length, 1);
  const token = tokens[0]!;
  const callbacks: Record<string, Callback> = {};
  for (const { Member: member } of token.members) {
    if (member.kind === "Helper") continue;
    assert.match(member.kind, /^(Mint|Burn|Attach|Detach)$/);
    assert.ok(!Object.hasOwn(callbacks, member.name));
    callbacks[member.name] = {
      role: member.kind.toLowerCase(),
      parameters: member.parameters.map(parameter => {
        const { name, ty } = "Parameter" in parameter ? parameter.Parameter : parameter.Value;
        return [name, carrier(ty)];
      }),
      results: member.kind === "Mint" ? ["owner"] : member.result === "Unit" ? [] : [carrier(member.result)],
    };
  }
  return {
    owner: [module.id, token.name],
    callbacks,
    declared_storage: token.fields.map(({ Field }) => [Field.name, carrier(Field.ty), Field.indexed]),
  };
}

async function nativeSemantic(_root: string, entry: string): Promise<Semantic> {
  const directory = Bun.env.STARSTREAM_TOKEN_INTERFACE_NATIVE;
  assert.ok(directory, "Set STARSTREAM_TOKEN_INTERFACE_NATIVE to the pinned observer output directory");
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), await provenance(directory));
  const native = Bun.spawnSync([oraclePath(directory), entry]);
  assert.equal(native.exitCode, 0, native.stderr.toString());
  return (JSON.parse(native.stdout.toString()) as { semantic: Semantic }).semantic;
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === undefined);
const semantic = await withWorkspaceFixture({ ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] }, mode === "--native" ? nativeSemantic : checkedSemantic);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(semantic) }, readings: [] }));
