import assert from "node:assert/strict";
import { loadWorkspaceGraph } from "../../../../syntax/module-graph";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../../typecheck/run";
import {
  canonicalJSON, checkedFacts,
} from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { componentEventName, eventIdentity, type EventDeclaration } from "../../../event";
import { defaultOracle, provenance, verifyFixture } from "./provenance";

type Definition = string | { Event?: { declaration: EventDeclaration } };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type Graph = { Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module } | { Wasm: unknown })[] } };

function checkedEvents(directory: string, entry: string) {
  const checked = checkGraph(loadWorkspaceGraph(directory));
  assert.equal(checked.class, "finished", checked.reason);
  assert.equal(checked.cells.outcome, "completed");
  const graph = checked.cells.typed_module_graph as Graph;
  assert.deepEqual(graph.Modules.entries, [entry]);
  const module = graph.Modules.modules.flatMap(node =>
    "Module" in node ? [node.Module] : "Linked" in node ? [node.Linked] : []).find(node => node.id === entry);
  assert.ok(module, "Checked entry module is absent");
  const signatures = checkedFacts(checked as Parameters<typeof checkedFacts>[0]).signatures
    .filter(({ role }) => role === "abi-event");
  const declarations = module.program.Definitions.definitions.flatMap(definition =>
    typeof definition !== "string" && definition.Event ? [definition.Event.declaration] : []);
  assert.equal(declarations.length, signatures.length);

  return declarations.map(declaration => {
    const identity = eventIdentity(declaration);
    assert.equal(identity.module, entry);
    const signature = signatures.find(({ owner, name }) => owner === identity.abi && name === identity.name);
    assert.ok(signature, "Checked event signature is absent");
    const { abi, name } = componentEventName(declaration);
    return { interface: `starstream:events/${abi}`, name, parameters: signature.parameters, result: signature.result };
  });
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace, true);
assert.equal(inputs.entry_path, "main.star");
assert.deepEqual(inputs.fixture_paths, ["counter.star"]);
assert.equal(inputs.fixture_sources.length, inputs.fixture_paths.length);
verifyFixture(inputs.entry_path, inputs.source);
for (const [index, path] of inputs.fixture_paths.entries()) verifyFixture(path, inputs.fixture_sources[index]);

const observations = await withWorkspaceFixture(inputs, async directory => {
  if (!Bun.argv.includes("--native")) return checkedEvents(directory, inputs.entry_path);
  const oracle = Bun.env.STARSTREAM_NATIVE_MULTIFILE_EVENT_ORACLE ?? defaultOracle;
  assert.deepEqual(await Bun.file(oracle + ".provenance.json").json(), await provenance(oracle));
  const process = Bun.spawnSync([oracle, directory, inputs.entry_path]);
  assert.equal(process.exitCode, 0, process.stderr.toString());
  return JSON.parse(process.stdout.toString()) as { interface: string; name: string }[];
});
assert.ok(observations.length > 0, "Expected at least one event import");
observations.sort((left, right) => left.interface.localeCompare(right.interface) || left.name.localeCompare(right.name));
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(observations) }, readings: [] }));
