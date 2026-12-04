import assert from "node:assert/strict";
import { join } from "node:path";
import { runDefinition } from "../../../../../krs-run";
import { loadWorkspaceGraph } from "../../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../../typecheck/run";
import { oraclePath, pin, provenance, repository } from "./provenance";

type Signature = [string, string, string, string[], string[]];
type Declaration = { Declared: { module: string; kind: string; name: string } };
type Carrier = string;
type Script = { name: string; parameters: { Parameter: { ty: Carrier } }[]; result: Carrier };
type Program = { Definitions: { definitions: (string | { Script?: Script })[] } };
type Binding = {
  parameters: Carrier[];
  result: Carrier;
  target: { Coordinator?: { declaration: Declaration } };
};
type SourceModule = {
  id: string;
  program: Program;
  imports: Record<string, string>;
  bindings?: { Binding: Binding }[];
};
type CheckedGraph = { Modules: { entries: string[]; modules: ({ Module: SourceModule } | { Linked: SourceModule })[] } };
type Candidate = { Export: { declaration: Declaration; spelling: string } };

const contractScripts = "starstream:contract/scripts";
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: WorkspaceFixture & { test_suite: string };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace, true);
assert.equal(inputs.test_suite, "cross_contract");
assert.deepEqual([inputs.entry_path, ...inputs.fixture_paths].sort(), ["main.star", "other.star"]);
assert.equal(inputs.fixture_sources.length, 1);
for (const [path, source] of [
  [inputs.entry_path, inputs.source],
  [inputs.fixture_paths[0]!, inputs.fixture_sources[0]!],
] as const) {
  const target = `starstream-to-wasm/tests/multifile/cross_contract/${path}`;
  const original = Bun.spawnSync(["git", "show", `${pin}:${target}`], { cwd: repository });
  assert.equal(original.exitCode, 0, original.stderr.toString());
  assert.deepEqual(Buffer.from(source.$hex, "hex"), original.stdout, target);
}

function scalar(type: Carrier) {
  assert.match(type, /^(Bool|[IU](8|16|32|64))$/, `Unsupported coordination carrier ${JSON.stringify(type)}`);
  return type.toLowerCase();
}

async function checkedSignatures(root: string): Promise<Signature[]> {
  const { Modules: { modules, entries } } = elaborateGraph(loadWorkspaceGraph(root)) as CheckedGraph;
  assert.ok(entries.includes(inputs.entry_path));
  const checked = new Map(modules.map(node => {
    const module = "Module" in node ? node.Module : node.Linked;
    return [module.id, module] as const;
  }));
  const selected = checked.get(inputs.entry_path);
  assert.ok(selected);

  const signatures: Signature[] = [];
  for (const { Binding: binding } of selected.bindings ?? []) {
    const declaration = binding.target.Coordinator?.declaration;
    if (!declaration) continue;
    const { module, kind, name } = declaration.Declared;
    assert.equal(kind, "Coordinator");
    assert.notEqual(module, selected.id);
    assert.ok(entries.includes(module), "Provider must be a distinct contract entry");
    assert.ok(Object.values(selected.imports).includes(module), "Provider must be a resolved path dependency");
    const provider = checked.get(module);
    assert.ok(provider);
    const signature = provider.program.Definitions.definitions
      .find(definition => typeof definition !== "string" && definition.Script?.name === name);
    assert.ok(signature && typeof signature !== "string" && signature.Script);
    assert.deepEqual(binding.parameters, signature.Script.parameters.map(({ Parameter }) => Parameter.ty));
    assert.deepEqual(binding.result, signature.Script.result);

    const casePath = join(root, "coordination-spelling.json");
    await Bun.write(casePath, JSON.stringify({
      inputs: { PGM: "Observe", CHECKED: provider.program, MODULE_ID: provider.id },
    }));
    const end = runDefinition("starstream-typed-ast", "component-exports", "--case", casePath);
    assert.equal(end.class, "finished");
    const candidate = (end.cells.candidates as Candidate[])
      .find(({ Export }) => Export.declaration.Declared.name === name);
    assert.ok(candidate);
    assert.deepEqual(candidate.Export.declaration, declaration);
    signatures.push([module, contractScripts, candidate.Export.spelling,
      binding.parameters.map(scalar), binding.result === "Unit" ? [] : [scalar(binding.result)]]);
  }
  return signatures;
}

async function nativeSignatures(root: string): Promise<Signature[]> {
  const directory = Bun.env.STARSTREAM_COORDINATION_IMPORT_NATIVE;
  assert.ok(directory, "Set STARSTREAM_COORDINATION_IMPORT_NATIVE to the pinned observer output directory");
  const saved = await Bun.file(join(directory, "provenance.json")).json();
  assert.deepEqual(saved, await provenance(directory), "Pinned native observer attestation mismatch");
  const native = Bun.spawnSync([oraclePath(directory), root, inputs.entry_path, inputs.fixture_paths[0]!]);
  assert.equal(native.exitCode, 0, native.stderr.toString());
  return (JSON.parse(native.stdout.toString()) as { imports: Signature[] }).imports;
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const signatures = await withWorkspaceFixture(inputs, mode === "--native" ? nativeSignatures : checkedSignatures);
signatures.sort((left, right) => JSON.stringify(left).localeCompare(JSON.stringify(right)));
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(signatures) }, readings: [] }));
