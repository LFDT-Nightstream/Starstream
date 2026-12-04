import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory, runDefinition } from "../../../../../krs-run";
import { loadWorkspaceGraph } from "../../../../../syntax/module-graph";
import {
  type WorkspaceFixture, withWorkspaceFixture,
} from "../../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../../typecheck/run";

type Signature = [string, string[], string[]];
type Declaration = { Declared: { module: string; kind: string; name: string } };
type Script = { name: string; parameters: { Parameter: { ty: string } }[]; result: string };
type Program = { Definitions: { definitions: (string | { Script?: Script })[] } };
type SourceModule = { id: string; program: Program };
type CheckedGraph = { Modules: { entries: string[]; modules: ({ Module: SourceModule } | { Linked: SourceModule })[] } };
type LinkedExports = { guest: { image: { Linked: { exports: Record<string, Declaration> } } } };
type Candidate = { Export: { declaration: Declaration; spelling: string } };

const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: WorkspaceFixture & { test_suite: string };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace, true);
assert.match(inputs.test_suite, /^[a-z_]+$/);
assert.equal(inputs.fixture_paths.length, inputs.fixture_sources.length);
for (const [path, source] of [
  [inputs.entry_path, inputs.source] as const,
  ...inputs.fixture_paths.map((path, index) => [path, inputs.fixture_sources[index]!] as const),
]) {
  const target = `starstream-to-wasm/tests/multifile/${inputs.test_suite}/${path}`;
  const original = Bun.spawnSync(["git", "show", `${pin}:${target}`], { cwd: packageDirectory });
  assert.equal(original.exitCode, 0, original.stderr.toString());
  assert.deepEqual(Buffer.from(source.$hex, "hex"), original.stdout, target);
}

function scalar(type: string) {
  assert.match(type, /^(Bool|[IU](8|16|32|64))$/, `Unsupported checked coordinator carrier ${JSON.stringify(type)}`);
  return type.toLowerCase();
}

async function checkedSignatures(root: string): Promise<Signature[]> {
  const graph = elaborateGraph(loadWorkspaceGraph(root)) as CheckedGraph;
  assert.ok(graph.Modules.entries.includes(inputs.entry_path));
  const end = runDefinition("starstream-interpret", "run", "--input", `PGM=${JSON.stringify(graph)}`,
    "--input", `ENTRY=${JSON.stringify(inputs.entry_path)}`);
  assert.equal(end.class, "finished");
  assert.equal(end.cells.outcome, "completed");
  const { exports } = (end.cells as unknown as LinkedExports).guest.image.Linked;
  const modules = graph.Modules.modules.map((node) => "Module" in node ? node.Module : node.Linked);
  const signatures: Signature[] = [];
  for (const module of modules) {
    const selected = Object.entries(exports).filter(([, declaration]) => declaration.Declared.module === module.id);
    if (!selected.length) continue;
    const casePath = join(root, "export-spellings.json");
    await Bun.write(casePath, JSON.stringify({
      inputs: { PGM: "Observe", CHECKED: module.program, MODULE_ID: module.id },
    }));
    const spellings = runDefinition("starstream-typed-ast", "component-exports", "--case", casePath);
    assert.equal(spellings.class, "finished");
    const candidates = spellings.cells.candidates as Candidate[];
    for (const [name, declaration] of selected) {
      assert.equal(declaration.Declared.kind, "Coordinator");
      assert.equal(declaration.Declared.name, name);
      const candidate = candidates.find(({ Export }) =>
        Export.declaration.Declared.module === module.id && Export.declaration.Declared.name === name);
      assert.ok(candidate, `Missing checked component spelling for ${module.id}::${name}`);
      assert.deepEqual(candidate.Export.declaration, declaration);
      const signature = module.program.Definitions.definitions
        .find((definition) => typeof definition !== "string" && definition.Script?.name === name);
      assert.ok(signature && typeof signature !== "string" && signature.Script);
      const { parameters, result } = signature.Script;
      signatures.push([
        candidate.Export.spelling,
        parameters.map(({ Parameter }) => scalar(Parameter.ty)),
        result === "Unit" ? [] : [scalar(result)],
      ]);
    }
  }
  assert.equal(signatures.length, Object.keys(exports).length);
  return signatures;
}

function nativeSignatures(root: string): Signature[] {
  const oracle = Bun.env.STARSTREAM_MULTIFILE_COORDINATOR_EXPORT_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MULTIFILE_COORDINATOR_EXPORT_ORACLE to the pinned component observer");
  const result = Bun.spawnSync([oracle, root, inputs.entry_path]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return JSON.parse(result.stdout.toString()) as Signature[];
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const signatures = await withWorkspaceFixture(inputs, mode === "--native" ? nativeSignatures : checkedSignatures);
signatures.sort(([left], [right]) => left.localeCompare(right));
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(signatures) }, readings: [] }));
