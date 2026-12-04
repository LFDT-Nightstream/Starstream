import assert from "node:assert/strict";
import { join, resolve } from "node:path";
import type { WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";

type Inputs = Pick<WorkspaceFixture, "entry_path" | "source">;
type Request = { protocol: string; inputs: Inputs };
type NativeResult = { end: "final" } | { end: "rejected"; refused: { reason: string } };

const { protocol, inputs } = await Bun.stdin.json() as Request;
assert.equal(protocol, "kink-implementation/6");
const workspace = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../.."));
const { loadFixtureGraph, withWorkspaceFixture } = await import(join(workspace, "syntax/kink/workspace-fixture.ts")) as typeof import("../../../../syntax/kink/workspace-fixture");
const fixture: WorkspaceFixture = { ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] };
const krsCodes: Readonly<Record<string, string>> = {
  "unbound-name": "E0001",
  "enum-scrutinee-mismatch": "E0025",
};
const mode = Bun.argv[2];
assert.ok(mode === "native" || mode === "krs");
let code = "";
if (mode === "native") {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen-target module checker");
  const result = await withWorkspaceFixture(fixture, (_root, entry) => {
    const command = Bun.spawnSync([oracle, entry]);
    assert.equal(command.exitCode, 0, command.stderr.toString());
    return JSON.parse(command.stdout.toString()) as NativeResult;
  });
  if (result.end !== "final") {
    const refusal = /^type:entry:(E\d{4})$/.exec(result.refused.reason);
    assert.ok(refusal, result.refused.reason);
    code = refusal[1]!;
  }
} else {
  const { checkGraph } = await import(join(workspace, "typecheck/run.ts")) as typeof import("../../../run");
  const result = checkGraph(await loadFixtureGraph(fixture));
  if (result.class === "finished") {
    assert.equal(result.cells.outcome, "completed");
    assert.ok(result.cells.typed_module_graph);
    assert.deepEqual(result.cells.module_diagnostics, []);
  } else {
    assert.equal(result.class, "refused");
    assert.equal(result.cells.outcome, "rejected");
    assert.ok(result.reason);
    assert.deepEqual(result.cells.module_diagnostics, [{ Body: { module: inputs.entry_path, reason: result.reason } }]);
    code = krsCodes[result.reason]!;
    assert.ok(code, `Unmapped pattern diagnostic ${result.reason}`);
  }
}
console.log(JSON.stringify({ end: "final", cells: { diagnostic: code }, readings: [] }));
