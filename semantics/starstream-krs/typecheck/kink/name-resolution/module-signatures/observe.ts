import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type Diagnostic =
  | { Signature: { module: string; name: string; reason: string } }
  | { Body: { module: string; reason: string } }
  | { Import: { module: string; issue: { UnknownImportName: { name: string } } } };
type Outcome = { phase: string; diagnostics: { module: string; kind: string; code: string }[] };
type Published = { Exports: { bindings: Record<string, unknown> | [unknown, unknown][]; callables: string[] } };
type PublishedBody = { Module?: { id: string; program: unknown }; Linked?: { id: string; program: unknown } };

const request = await Bun.stdin.text();
const { protocol, inputs } = JSON.parse(request) as { protocol: string; inputs: WorkspaceFixture & { test_name: string } };
assert.equal(protocol, "kink-implementation/6");
const name = inputs.test_name;
const mode = Bun.argv[2];

function native(): Outcome {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--disclosure-warning-diagnostics"], { stdin: Buffer.from(request) });
  if (mode === "--native-panic") {
    assert.equal(name, "retained-record-panic");
    assert.equal(result.exitCode, 101);
    assert.match(result.stderr.toString(), /infer\.rs:733:.*\nNo errors, but typed definition was unused:/);
    assert.match(result.stderr.toString(), /name: "Kept"/);
    return { phase: "failed-with-retained-typed-record", diagnostics: [] };
  }
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const { reports } = JSON.parse(result.stdout.toString()) as { reports: (Outcome & { facet: string })[] };
  const graph = reports.find(({ facet }) => facet === "graph");
  assert.ok(graph);
  return { phase: graph.phase, diagnostics: graph.diagnostics.map(({ module, kind, code }) => ({ module, kind, code })) };
}

function signatureCode(reason: string) {
  assert.equal(reason, "unknown-parameter-type");
  return "E0011";
}

function codeOf(diagnostic: Diagnostic) {
  const kind = "error";
  if ("Signature" in diagnostic) {
    const { module, reason } = diagnostic.Signature;
    return { module, kind, code: signatureCode(reason) };
  }
  if ("Body" in diagnostic) {
    const { module, reason } = diagnostic.Body;
    assert.equal(reason, "unbound-name");
    return { module, kind, code: "E0001" };
  }
  assert.equal(diagnostic.Import.issue.UnknownImportName.name, "broken");
  return { module: diagnostic.Import.module, kind, code: "E0037" };
}

async function krs(): Promise<Outcome> {
  const checked = checkGraph(await loadFixtureGraph(inputs));
  const cells = checked.cells;
  const diagnostics = cells.module_diagnostics as Diagnostic[];
  const helper = (cells.module_declarations as Record<string, Published>)["helper.star"].Exports;
  const helperNames = name === "retained-record-panic" ? [] : name === "two-declaration-errors" ? ["after"] :
    ["accepted", "body-error-control"].includes(name) ? ["before", "broken", "after"] : ["before", "after"];
  assert.deepEqual(helper.callables, helperNames);
  if (name === "retained-record-panic") {
    assert.ok(Array.isArray(helper.bindings));
    assert.deepEqual(helper.bindings.map(([key]) => key), [{ Type: { name: "Kept" } }]);
  } else {
    assert.deepEqual(Object.keys(helper.bindings).sort(), [...helperNames].sort());
  }
  assert.deepEqual(cells.warnings, []);
  assert.deepEqual(cells.seen, ["helper.star", "main.star"]);
  if (name === "accepted") {
    assert.equal(checked.class, "finished");
    assert.equal(cells.outcome, "completed");
    assert.deepEqual(diagnostics, []);
    return { phase: "accepted", diagnostics: [] };
  }
  assert.equal(checked.class, "refused");
  assert.equal(cells.outcome, "rejected");
  assert.deepEqual(cells.typed_module_graph, { Modules: { entries: [], modules: [] } });
  const provisional = (cells.modules as PublishedBody[]).map(({ Module, Linked }) => Module ?? Linked);
  assert.ok(provisional.every(item => item?.id !== "helper.star"), "The failed helper must have no checked body artifact");
  const successfulImporter = ["successful-siblings", "body-error-control", "retained-record-panic"].includes(name);
  assert.equal(provisional.some(item => item?.id === "main.star"), successfulImporter);
  if (name === "successful-siblings") {
    const importer = provisional.find(item => item?.id === "main.star");
    const program = importer?.program as { Definitions: { definitions: { Script?: {
      name: string; body: { Tail: { value: { Call: { callee: unknown } } } };
    } }[] } };
    const run = program.Definitions.definitions.find(({ Script }) => Script?.name === "run")?.Script;
    assert.deepEqual(run?.body.Tail.value.Call.callee, { Local: { declaration: {
      Declared: { kind: "Helper", module: "helper.star", name: "after" },
    } } });
  }
  const signatures = diagnostics.flatMap(diagnostic => "Signature" in diagnostic ? [diagnostic.Signature.name] : []);
  assert.deepEqual(signatures, name === "body-error-control" ? [] : name === "two-declaration-errors" ? ["before", "broken"] : ["broken"]);
  if ("Signature" in diagnostics[0]) {
    assert.deepEqual(cells.module_diagnostic, diagnostics[0]);
    assert.equal(cells.reason, diagnostics[0].Signature.reason);
  }
  return { phase: "type-rejected", diagnostics: diagnostics.map(codeOf) };
}

const report = mode === "--native" || mode === "--native-panic" ? native() : await krs();
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(report) }, readings: [] }));
