import assert from "node:assert/strict";
import { join } from "node:path";
import { loadFixtureGraph, type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type Diagnostic = { module: string; code: string; kind: string };
type CheckedDiagnostic = { Body: { module: string; reason: string } } | { At: { diagnostic: CheckedDiagnostic } };
type ExactCase = { name: string; sourceSha256: string; expected: Diagnostic[]; call?: unknown };
type ExactReceipt = { pin: string; oracleSha256: string; cases: ExactCase[] };

const receipt = await Bun.file(join(import.meta.dir, "EXACT-RECEIPT.json")).json() as ExactReceipt;
assert.equal(receipt.pin, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: Pick<WorkspaceFixture, "source" | "entry_path"> & Partial<WorkspaceFixture>;
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.workspace ?? false, false);
assert.deepEqual(inputs.fixture_paths ?? [], []);
assert.deepEqual(inputs.fixture_sources ?? [], []);

const exact = receipt.cases.find(({ name }) => name + ".star" === inputs.entry_path);
assert.ok(exact, "Missing exact source receipt");
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), exact.sourceSha256);
assert.deepEqual(bytes, Buffer.from(await Bun.file(join(import.meta.dir, "fixtures", inputs.entry_path)).bytes()));
const fixture: WorkspaceFixture = { ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] };

const nativeCodes = new Map([
  ["unbound-name", "E0001"],
  ["field-access-unknown-field", "E0022"],
  ["non-exhaustive-match", "E0027"],
  ["unreachable-pattern", "E0028"],
  ["not-callable", "E0029"],
  ["call-argument-count", "E0030"],
]);

function project(diagnostic: CheckedDiagnostic): Diagnostic {
  if ("At" in diagnostic) return project(diagnostic.At.diagnostic);
  assert.ok("Body" in diagnostic, JSON.stringify(diagnostic));
  const { module, reason } = diagnostic.Body;
  const code = nativeCodes.get(reason);
  assert.ok(code, `Unexpected checked diagnostic ${reason}`);
  return { module, code, kind: "error" };
}

function calls(value: unknown): unknown[] {
  if (value === null || typeof value !== "object") return [];
  const descendants = Object.values(value).flatMap(calls);
  return "Call" in value ? [value.Call, ...descendants] : descendants;
}

async function native(): Promise<Diagnostic[]> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen completion checker");
  assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"), receipt.oracleSha256);
  return withWorkspaceFixture(fixture, (root, entry) => {
    const run = Bun.spawnSync([oracle, entry, root]);
    assert.equal(run.exitCode, 0, run.stderr.toString());
    return (JSON.parse(run.stdout.toString()) as { diagnostics: Diagnostic[] }).diagnostics;
  });
}

async function model(expected: ExactCase): Promise<Diagnostic[]> {
  const checked = checkGraph(await loadFixtureGraph(fixture));
  const diagnostics = (checked.cells.module_diagnostics as CheckedDiagnostic[]).map(project);
  if (expected.expected.length === 0) {
    assert.equal(checked.class, "finished", checked.reason);
    assert.equal(checked.cells.outcome, "completed");
    assert.ok(checked.cells.typed_module_graph);
    if (expected.call !== undefined) assert.deepEqual(calls(checked.cells.typed_module_graph), [expected.call]);
  } else {
    assert.equal(checked.class, "refused", checked.reason);
    assert.equal(checked.cells.outcome, "rejected");
  }
  return diagnostics;
}

const side = Bun.argv[2];
assert.ok(side === "--native" || side === "--krs");
const diagnostics = await (side === "--native" ? native() : model(exact));
const triples = (rows: Diagnostic[]) => rows.map(({ module, code, kind }) => [module, code, kind]);
assert.deepEqual(triples(diagnostics), triples(exact.expected));
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(triples(diagnostics)) }, readings: [] }));
