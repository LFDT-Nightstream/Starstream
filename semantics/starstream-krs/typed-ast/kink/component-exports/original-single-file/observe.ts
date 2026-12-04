import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory, runDefinition } from "../../../../krs-run";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkedSnapshotCatalog } from "../../../../typecheck/kink/upstream/checked-facts/snapshot-inputs";
import { elaborateGraph } from "../../../../typecheck/run";
import { defaultOracle, observerIdentity, pinnedFile, repository } from "./native-reference";

type Parameter = { Parameter: { name: string; ty: string } };
type Script = { name: string; parameters: Parameter[]; result: string };
type Program = { Definitions: { definitions: (string | { Script?: Script })[] } };
type SourceModule = { id: string; program: Program };
type CheckedGraph = { Modules: { entries: string[]; modules: { Module: SourceModule }[] } };
type Candidate = { Export: { declaration: { Declared: { module: string; kind: string; name: string } }; spelling: string } };
type Signature = [string, [string, string][], string[]];

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace, false);
assert.match(inputs.entry_path, /^[a-z_]+\.star$/);
assert.equal(inputs.fixture_paths.length, 0);
assert.equal(inputs.fixture_sources.length, 0);
const fixture = `starstream-to-wasm/tests/inputs/${inputs.entry_path}`;
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), pinnedFile(fixture), fixture);

function scalar(type: string) {
  assert.match(type, /^(Bool|[IU](8|16|32|64))$/, `Unsupported checked coordinator carrier ${JSON.stringify(type)}`);
  return type.toLowerCase();
}

async function checkedSignatures(root: string, entry: string): Promise<Signature[]> {
  if (inputs.entry_path === "blockheight.star") {
    const wit = "starstream-to-wasm/wit/cardano.wit";
    assert.deepEqual(Buffer.from(await Bun.file(join(repository, wit)).bytes()), pinnedFile(wit), wit);
  }
  const catalog = await checkedSnapshotCatalog(inputs.entry_path, packageDirectory, repository);
  const graph = elaborateGraph(loadModuleGraph(entry, root), catalog) as CheckedGraph;
  assert.deepEqual(graph.Modules.entries, [inputs.entry_path]);
  const module = graph.Modules.modules.find(({ Module }) => Module.id === inputs.entry_path)?.Module;
  assert.ok(module, "Missing checked component entry");
  const casePath = join(root, "component-interface.json");
  await Bun.write(casePath, JSON.stringify({
    inputs: { PGM: "Plan", CHECKED: module.program, MODULE_ID: module.id },
  }));
  const end = runDefinition("starstream-typed-ast", "component-interface", "--case", casePath);
  assert.equal(end.class, "finished");
  assert.equal(end.cells.outcome, "completed");
  const { Ready: { exports } } = end.cells.plan as { Ready: { exports: Candidate[] } };
  return exports.map(({ Export: { declaration: { Declared }, spelling } }) => {
    assert.equal(Declared.kind, "Coordinator");
    assert.equal(Declared.module, module.id);
    const signature = module.program.Definitions.definitions
      .find((definition): definition is { Script: Script } =>
        typeof definition === "object" && definition.Script?.name === Declared.name)?.Script;
    assert.ok(signature, `Missing checked signature for ${Declared.name}`);
    return [spelling, signature.parameters.map(({ Parameter }) => [Parameter.name, scalar(Parameter.ty)]),
      signature.result === "Unit" ? [] : [scalar(signature.result)]];
  });
}

async function nativeSignatures(_root: string, entry: string): Promise<Signature[]> {
  const oracle = Bun.env.STARSTREAM_SINGLE_COORDINATOR_WIT_ORACLE ?? defaultOracle;
  const { native_revision, observer_source_sha256, binary_sha256 } = await Bun.file(oracle + ".provenance.json").json();
  assert.deepEqual({ native_revision, observer_source_sha256, binary_sha256 }, await observerIdentity(oracle),
    "Coordinator WIT observer must come from the pinned build");
  const result = Bun.spawnSync([oracle, entry]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return JSON.parse(result.stdout.toString()) as Signature[];
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const signatures = await withWorkspaceFixture(inputs, mode === "--native" ? nativeSignatures : checkedSignatures);
signatures.sort(([left], [right]) => left.localeCompare(right));
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(signatures) }, readings: [] }));
