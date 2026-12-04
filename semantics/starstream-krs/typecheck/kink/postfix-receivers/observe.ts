import assert from "node:assert/strict";
import { join } from "node:path";
import { loadFixtureGraph, withWorkspaceFixture, type WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../run";

type NativeDiagnostic = { module: string; code: string; kind: string };
type Diagnostic = NativeDiagnostic | { module: string; kind: "error"; reason: string };
type Observation =
  | { phase: "accepted" }
  | { phase: "rejected"; diagnostics: Diagnostic[] }
  | { phase: "unsupported"; reason: string };
type GraphDiagnostic =
  | { Body: { module: string; reason: string } }
  | { At: { diagnostic: GraphDiagnostic } };
type Script = { name: string; body: { Tail?: { value: { MethodCall?: {
  receiver: { Block?: unknown };
  callee: unknown;
  result: unknown;
} } } } };
type Module = { id: string; program: {
  Definitions: { definitions: (string | { Script?: Script })[] };
} };
type CheckedGraph = { Modules: { modules: ({ Module: Module } | { Linked: Module })[] } };

const codes = new Map([
  ["unbound-name", "E0001"],
  ["field-access-requires-record", "E0021"],
  ["field-access-unknown-field", "E0022"],
  ["not-callable", "E0029"],
]);

function checkedDiagnostic(value: GraphDiagnostic): Diagnostic {
  if ("At" in value) return checkedDiagnostic(value.At.diagnostic);
  assert.ok("Body" in value, JSON.stringify(value));
  const { module, reason } = value.Body;
  const code = codes.get(reason);
  return code ? { module, code, kind: "error" } : { module, kind: "error", reason };
}

function checkedReceiver(graph: CheckedGraph, entry: string) {
  const modules = graph.Modules.modules.map(module => "Module" in module ? module.Module : module.Linked);
  const script = modules.find(module => module.id === entry)?.program.Definitions.definitions
    .find(definition => typeof definition !== "string" && definition.Script?.name === "run");
  assert.ok(script && typeof script !== "string");
  const call = script.Script?.body.Tail?.value.MethodCall;
  assert.ok(call?.receiver.Block, "Expected the block receiver before method dispatch");
  assert.deepEqual(call.callee, { Method: { declaration: { Declared: {
    module: entry, kind: "Method", name: "Counter::value",
  } } } });
  assert.equal(call.result, "I64");
}

async function krs(inputs: WorkspaceFixture): Promise<Observation> {
  const checked = checkGraph(await loadFixtureGraph(inputs));
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    assert.deepEqual(checked.cells.module_diagnostics, []);
    checkedReceiver(checked.cells.typed_module_graph as CheckedGraph, inputs.entry_path);
    return { phase: "accepted" };
  }
  assert.equal(checked.class, "refused");
  assert.ok(checked.reason);
  if (checked.cells.outcome === "unsupported") return { phase: "unsupported", reason: checked.reason };
  assert.equal(checked.cells.outcome, "rejected");
  const diagnostics = (checked.cells.module_diagnostics as GraphDiagnostic[]).map(checkedDiagnostic);
  assert.ok(diagnostics.length, checked.reason);
  return { phase: "rejected", diagnostics };
}

async function native(root: string, entry: string): Promise<Observation> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen 583a module checker");
  const digest = Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).arrayBuffer(), "hex");
  assert.equal(digest, "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754");
  const result = Bun.spawnSync([oracle, entry, root]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const { diagnostics } = JSON.parse(result.stdout.toString()) as { diagnostics: NativeDiagnostic[] };
  return diagnostics.length
    ? { phase: "rejected", diagnostics: diagnostics.map(({ module, code, kind }) => ({ module, code, kind })) }
    : { phase: "accepted" };
}

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: Pick<WorkspaceFixture, "entry_path" | "source">;
};
assert.equal(protocol, "kink-implementation/6");
assert.match(inputs.entry_path, /^[a-z-]+\.star$/);
const fixture = await Bun.file(join(import.meta.dir, "fixtures", inputs.entry_path)).bytes();
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(fixture));

const workspace: WorkspaceFixture = { ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] };
const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const observation = mode === "--native" ? await withWorkspaceFixture(workspace, native) : await krs(workspace);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
