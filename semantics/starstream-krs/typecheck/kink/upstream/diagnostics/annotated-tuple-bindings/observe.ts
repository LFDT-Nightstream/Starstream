import assert from "node:assert/strict";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../../run";
import { nativeDiagnosticCategory, observeNativeCheck } from "../../../native-diagnostic";

type Inputs = Pick<WorkspaceFixture, "source" | "entry_path">;
type Assignment = { slot: number; value: unknown; next: Body };
type Body = { Assign: Assignment } | { Tail: { value: unknown } };
type NestedGraph = {
  Modules: { modules: { Module: { id: string; program: {
    Definitions: { definitions: { Helper: { name: string; result: string; body: Body } }[] };
  } } }[] };
};

const nativeCodes = {
  E0008: "E0008",
  E0045: "E0045",
  E0056: "E0056",
};
const checkerCodes = new Map([
  ["type-mismatch", "E0008"],
  ["public-binding-requires-disclosure", "E0045"],
  ["tuple-pattern-shape", "E0056"],
]);

function assignment(body: Body) {
  assert.ok("Assign" in body, "Expected one checked tuple binding initialization");
  return body.Assign;
}

function pair(first: unknown, second: unknown) {
  return { Tuple: { members: { More: { head: first, rest: { More: { head: second, rest: "End" } } } } } };
}

function element(tuple: unknown, index: number, ty: unknown) {
  return { TupleElement: { tuple, index, ty } };
}

function checkNestedTypes(graph: NestedGraph, entry: string) {
  const [module] = graph.Modules.modules;
  assert.equal(graph.Modules.modules.length, 1);
  assert.equal(module.Module.id, entry);
  const { definitions } = module.Module.program.Definitions;
  assert.equal(definitions.length, 1);
  const { name, result, body } = definitions[0].Helper;
  assert.equal(name, "pick");
  assert.equal(result, "U8");

  const subject = assignment(body);
  const initializer = subject.value as { Tuple: { ty: unknown } };
  const inner = pair("Bool", "U16");
  const outer = pair("U8", inner);
  assert.deepEqual(initializer.Tuple.ty, outer);
  const tuple = { ValueLocal: { slot: subject.slot, ty: outer } };

  const left = assignment(subject.next);
  const flag = assignment(left.next);
  const count = assignment(flag.next);
  assert.deepEqual(left.value, element(tuple, 0, "U8"));
  const nested = element(tuple, 1, inner);
  assert.deepEqual(flag.value, element(nested, 0, "Bool"));
  assert.deepEqual(count.value, element(nested, 1, "U16"));
  assert.equal(new Set([subject.slot, left.slot, flag.slot, count.slot]).size, 4);
  assert.deepEqual(count.next, { Tail: { value: { Local: { slot: left.slot, ty: "U8" } } } });
}

function nativeDiagnostics(inputs: Inputs) {
  const source = Buffer.from(inputs.source.$hex, "hex").toString("utf8");
  const result = observeNativeCheck(source, inputs.entry_path);
  return result.end === "final" ? [] : [nativeDiagnosticCategory(result, nativeCodes)];
}

async function checkerDiagnostics(inputs: Inputs) {
  const graph = await loadFixtureGraph({
    ...inputs,
    fixture_paths: [],
    fixture_sources: [],
    workspace: false,
  });
  const result = checkGraph(graph);
  if (result.class === "finished" && result.cells.outcome === "completed") {
    if (inputs.entry_path === "nested-annotation.star") {
      checkNestedTypes(result.cells.typed_module_graph as NestedGraph, inputs.entry_path);
    }
    return [];
  }
  assert.equal(result.class, "refused");
  assert.equal(result.cells.outcome, "rejected");
  const diagnostics = result.cells.module_diagnostics as { Body: { module: string; reason: string } }[];
  assert.equal(diagnostics.length, 1);
  const { Body: { module, reason } } = diagnostics[0];
  assert.equal(module, inputs.entry_path);
  const code = checkerCodes.get(reason);
  assert.ok(code, `Unexpected KRS diagnostic family ${reason}`);
  return [code];
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
assert.ok(inputs.entry_path.endsWith(".star"));
const codes = Bun.argv.includes("--native") ? nativeDiagnostics(inputs) : await checkerDiagnostics(inputs);
const diagnostic = JSON.stringify({ phase: codes.length ? "type-rejected" : "accepted", codes });
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
