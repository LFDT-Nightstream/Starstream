import assert from "node:assert/strict";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../run";
import { nativeDiagnosticCategory, observeNativeCheck } from "../native-diagnostic";

type Inputs = Pick<WorkspaceFixture, "source" | "entry_path">;
type CheckedGraph = {
  Modules: {
    modules: {
      Module: {
        id: string;
        program: {
          Definitions: {
            definitions: {
              Helper: { name: string; result: unknown; parameters: unknown[]; body: unknown };
            }[];
          };
        };
      };
    }[];
  };
};

function nativeCodes(inputs: Inputs): string[] {
  const source = Buffer.from(inputs.source.$hex, "hex").toString("utf8");
  const result = observeNativeCheck(source, inputs.entry_path);
  return result.end === "final" ? [] : [nativeDiagnosticCategory(result, { E0009: "E0009" })];
}

function checkUnitArtifact(graph: CheckedGraph, entry: string) {
  const { modules } = graph.Modules;
  assert.equal(modules.length, 1);
  const { id, program } = modules[0].Module;
  assert.equal(id, entry);
  const { definitions } = program.Definitions;
  assert.equal(definitions.length, 1);
  const helper = definitions[0].Helper;
  assert.equal(helper.name, "keep");
  assert.equal(helper.result, "Unit");
  assert.deepEqual(helper.parameters, [{ Value: { name: "value", slot: 0, ty: "Unit" } }]);
  assert.deepEqual(helper.body, { Tail: { value: { ValueArgument: { slot: 0, ty: "Unit" } } } });
}

async function checkerCodes(inputs: Inputs): Promise<string[]> {
  const graph = await loadFixtureGraph({
    ...inputs, fixture_paths: [], fixture_sources: [], workspace: false,
  });
  const checked = checkGraph(graph);
  if (checked.class === "finished" && checked.cells.outcome === "completed") {
    checkUnitArtifact(checked.cells.typed_module_graph as CheckedGraph, inputs.entry_path);
    return [];
  }
  assert.equal(checked.class, "refused");
  assert.equal(checked.cells.outcome, "rejected");
  assert.deepEqual(checked.cells.module_diagnostics, [
    { Body: { module: inputs.entry_path, reason: "return-mismatch" } },
  ]);
  return ["E0009"];
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
const codes = Bun.argv.includes("--native") ? nativeCodes(inputs) : await checkerCodes(inputs);
const diagnostic = JSON.stringify({ phase: codes.length ? "type-rejected" : "accepted", codes });
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
