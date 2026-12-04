import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { canonicalJSON } from "../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { type CheckedEvent, componentEventName, eventIdentity } from "../../../event";
import { oraclePath, pin, provenance, repository } from "./provenance";

type Parameter = { Parameter: { name: string; ty: string } };
type Definition = string | { Event?: CheckedEvent<Parameter>["Event"] };
type Module = { id: string; program: { Definitions: { definitions: Definition[] } } };
type Graph = { Modules: { entries: string[]; modules: ({ Module: Module } | { Linked: Module })[] } };
type Signature = { interface: string; name: string; parameters: [string, string][]; result: string };

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: Pick<WorkspaceFixture, "entry_path" | "source">;
};
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^[a-z_]+\.star$/);
const target = `starstream-to-wasm/tests/inputs/${inputs.entry_path}`;
const original = Bun.spawnSync(["git", "show", `${pin}:${target}`], { cwd: repository });
assert.equal(original.exitCode, 0, original.stderr.toString());
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), original.stdout, target);

function scalar(ty: string): string {
  assert.match(ty, /^(Bool|[IU](8|16|32|64))$/, `Expected the scalar original event parameter, got ${ty}`);
  return ty.toLowerCase();
}

function parameterLabel(name: string): string {
  assert.match(name, /^[a-z]+(?:_[a-z]+)*$/, "Original parameter labels use lowercase ASCII words");
  return name.replaceAll("_", "-");
}

function checkedEvents(directory: string, path: string): Signature[] {
  const graph = elaborateGraph(loadModuleGraph(path, directory)) as Graph;
  assert.deepEqual(graph.Modules.entries, [inputs.entry_path]);
  assert.equal(graph.Modules.modules.length, 1);
  const node = graph.Modules.modules[0]!;
  const module = "Module" in node ? node.Module : node.Linked;
  assert.equal(module.id, inputs.entry_path);
  return module.program.Definitions.definitions.flatMap(definition => {
    if (typeof definition === "string" || !definition.Event) return [];
    const { declaration, parameters } = definition.Event;
    assert.equal(eventIdentity(declaration).module, inputs.entry_path);
    const { abi, name } = componentEventName(declaration);
    return [{
      interface: `starstream:events/${abi}`, name,
      parameters: parameters.map(({ Parameter }) => [parameterLabel(Parameter.name), scalar(Parameter.ty)]),
      result: "unit",
    }];
  });
}

async function nativeEvents(_directory: string, path: string): Promise<Signature[]> {
  const directory = Bun.env.STARSTREAM_SINGLE_FILE_EVENT_NATIVE;
  assert.ok(directory, "Set STARSTREAM_SINGLE_FILE_EVENT_NATIVE to the pinned observer output directory");
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), await provenance(directory));
  const result = Bun.spawnSync([oraclePath(directory), path]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return JSON.parse(result.stdout.toString()) as Signature[];
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const events = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, mode === "--native" ? nativeEvents : checkedEvents);
events.sort((left, right) => left.interface.localeCompare(right.interface) || left.name.localeCompare(right.name));
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(events) }, readings: [] }));
