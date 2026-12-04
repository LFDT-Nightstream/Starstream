import assert from "node:assert/strict";
import { loadFixtureGraph, withWorkspaceFixture, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type Diagnostic =
  | { Signature: { module: string; reason: string } }
  | { Body: { module: string; reason: string } }
  | { Import: { module: string; issue: Record<string, unknown> } }
  | { UnknownNamespace: { module: string; name: string } };

const diagnosticCodes: Readonly<Record<string, string>> = {
  "unknown-parameter-type": "E0011",
  "unbound-name": "E0001",
};

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
const diagnostic = Bun.argv.includes("--native")
  ? await withWorkspaceFixture(inputs, (root, entry) => {
    const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
    assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the module checker built at 583a8b25");
    const result = Bun.spawnSync([oracle, entry, root]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    const { diagnostics } = JSON.parse(result.stdout.toString()) as {
      diagnostics: { module: string; code: string }[];
    };
    return diagnostics.map(({ module, code }) => [module, code]);
  })
  : await krsDiagnostics(inputs);

async function krsDiagnostics(fixture: WorkspaceFixture) {
  const checked = checkGraph(await loadFixtureGraph(fixture));
  const diagnostics = checked.cells.module_diagnostics as Diagnostic[];
  assert.ok(Array.isArray(diagnostics));
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    assert.equal(diagnostics.length, 0);
    assert.ok(checked.cells.typed_module_graph);
  } else {
    assert.equal(checked.class, "refused");
    assert.equal(checked.cells.outcome, "rejected");
    assert.ok(checked.reason);
  }
  return diagnostics.map((item) => {
    if ("UnknownNamespace" in item) {
      assert.equal(item.UnknownNamespace.name, "Counter");
      return [item.UnknownNamespace.module, "E0017"];
    }
    if ("Import" in item) {
      const kinds = Object.keys(item.Import.issue);
      return [item.Import.module, kinds.includes("UnknownImportName") ? "E0037" : kinds.join(",")];
    }
    const { module, reason } = "Signature" in item ? item.Signature : item.Body;
    return [module, diagnosticCodes[reason] ?? reason];
  });
}

console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(diagnostic) }, readings: [] }));
