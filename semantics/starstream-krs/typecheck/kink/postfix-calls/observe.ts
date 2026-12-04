import assert from "node:assert/strict";
import { join } from "node:path";
import { loadFixtureGraph, withWorkspaceFixture, type WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../run";

type Inputs = Pick<WorkspaceFixture, "entry_path" | "source"> & Partial<WorkspaceFixture>;
type Request = { protocol: string; inputs: Inputs };
type Observation =
  | { phase: "accepted" }
  | { phase: "type-rejected"; code: string }
  | { phase: "unsupported"; reason: string };

const codes: Readonly<Record<string, string>> = {
  "unbound-name": "E0001",
  "unsigned-negation": "E0005",
  "binary-operand-mismatch": "E0006",
  "condition-not-bool": "E0007",
  "field-access-unknown-field": "E0022",
  "not-callable": "E0029",
  "call-argument-count": "E0030",
  "call-argument-type": "E0031",
};

async function native(inputs: WorkspaceFixture): Promise<Observation> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE ?? join(import.meta.dir, ".native-check-oracle");
  const actual = await withWorkspaceFixture(inputs, (_root, entry) => {
    const result = Bun.spawnSync([oracle, entry]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    return JSON.parse(result.stdout.toString()) as { end: string; refused?: { reason: string } };
  });
  if (actual.end === "final") return { phase: "accepted" };
  assert.equal(actual.end, "rejected");
  const first = actual.refused?.reason.split("|")[0];
  const match = first?.match(/^type:entry:(E[0-9]{4})$/);
  assert.ok(match, `Expected a native entry type diagnostic, got ${first}`);
  return { phase: "type-rejected", code: match[1] };
}

async function model(inputs: WorkspaceFixture): Promise<Observation> {
  const result = checkGraph(await loadFixtureGraph(inputs));
  if (result.class === "finished") {
    assert.equal(result.cells.outcome, "completed");
    assert.ok(result.cells.typed_module_graph, "Expected a completed checked graph");
    assert.deepEqual(result.cells.module_diagnostics, []);
    return { phase: "accepted" };
  }
  assert.equal(result.class, "refused");
  assert.ok(result.reason, "Expected a checker refusal reason");
  if (result.cells.outcome === "unsupported") return { phase: "unsupported", reason: result.reason };

  assert.equal(result.cells.outcome, "rejected");
  const first = (result.cells.module_diagnostics as { Body: { module: string; reason: string } }[])[0];
  assert.deepEqual(first, { Body: { module: inputs.entry_path, reason: result.reason } });
  const code = codes[result.reason];
  assert.ok(code, `Unmapped call diagnostic ${result.reason}`);
  return { phase: "type-rejected", code };
}

const { protocol, inputs } = await Bun.stdin.json() as Request;
assert.equal(protocol, "kink-implementation/6");
const mode = Bun.argv[2];
assert.ok(mode === "native" || mode === "krs");
const fixture: WorkspaceFixture = {
  ...inputs,
  fixture_paths: inputs.fixture_paths ?? [],
  fixture_sources: inputs.fixture_sources ?? [],
  workspace: inputs.workspace ?? false,
};
const diagnostic = mode === "native" ? await native(fixture) : await model(fixture);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(diagnostic) }, readings: [] }));
