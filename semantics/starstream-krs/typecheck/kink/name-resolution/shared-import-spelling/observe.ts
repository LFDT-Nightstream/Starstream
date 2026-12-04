import assert from "node:assert/strict";
import { loadFixtureGraph, withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type Diagnostic = { code: string; kind: "error"; module: string };
type GraphDiagnostic =
  { At: { diagnostic: GraphDiagnostic } } |
  { Body: { module: string; reason: string } } |
  { UnknownNamespace: { module: string; name: string } };

function diagnostic({ code, kind, module }: Diagnostic): Diagnostic {
  return { code, kind, module };
}

function krsDiagnostic(value: GraphDiagnostic): Diagnostic {
  if ("At" in value) return krsDiagnostic(value.At.diagnostic);
  if ("UnknownNamespace" in value) {
    assert.equal(value.UnknownNamespace.name, "Port");
    return { code: "E0017", kind: "error", module: value.UnknownNamespace.module };
  }
  assert.ok("Body" in value);
  assert.equal(value.Body.reason, "unbound-name");
  return { code: "E0001", kind: "error", module: value.Body.module };
}

const request = JSON.parse(await Bun.stdin.text()) as { protocol: string; inputs: WorkspaceFixture };
assert.equal(request.protocol, "kink-implementation/6");

async function nativeDiagnostics(root: string, entry: string) {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the completion-pin checker");
  const fingerprint = Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).arrayBuffer(), "hex");
  assert.equal(fingerprint, "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754");
  const result = Bun.spawnSync([oracle, entry, root]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const output = JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] };
  return output.diagnostics.map(diagnostic);
}

async function krsDiagnostics(inputs: WorkspaceFixture) {
  const graph = await loadFixtureGraph(inputs);
  const result = checkGraph(graph);
  const diagnostics = (result.cells.module_diagnostics as GraphDiagnostic[]).map(krsDiagnostic);
  assert.equal(result.class, diagnostics.length ? "refused" : "finished");
  assert.equal(result.cells.outcome, diagnostics.length ? "rejected" : "completed");
  return diagnostics;
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const diagnostics = mode === "--native"
  ? await withWorkspaceFixture(request.inputs, nativeDiagnostics)
  : await krsDiagnostics(request.inputs);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(diagnostics) }, readings: [] }));
