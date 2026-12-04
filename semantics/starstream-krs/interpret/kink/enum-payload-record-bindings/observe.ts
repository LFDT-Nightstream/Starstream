import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { fixture } from "../../../typecheck/kink/enum-payload-record-bindings/fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { interpretProgram } from "../../run";
import { oraclePath, provenance } from "../disclosure-execution/provenance";

type Trace = { application_events: { Emit: {
  declaration: { AbiEvent: { module: string; abi: string; name: string } };
  values: unknown[];
} }[] };

const { inputs, workspace, expected, receipt } = await fixture();
assert.equal(inputs.test_name, "Observe");
assert.ok(expected.events);
const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");

const events = await withWorkspaceFixture(workspace, async (root, entry) => {
  if (mode === "--native") {
    const directory = Bun.env.STARSTREAM_ENUM_PAYLOAD_GUEST_NATIVE;
    assert.ok(directory, "Set STARSTREAM_ENUM_PAYLOAD_GUEST_NATIVE to the pinned disclosure observer directory");
    const oracle = oraclePath(directory);
    assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), await provenance(directory));
    assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"), receipt.guestSha256);
    const result = Bun.spawnSync([oracle, entry, "test", inputs.test_name!]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    const { events } = JSON.parse(result.stdout.toString()) as { events: number[] };
    assert.deepEqual(events, expected.events);
    return events;
  }

  const graph = elaborateGraph(loadModuleGraph(entry, root));
  const module = inputs.entry_path;
  const result = interpretProgram(graph, [{ RunTest: { module, index: 0 } }], module);
  assert.equal(result.class, "finished", result.reason);
  assert.equal(result.cells.outcome, "completed");
  const { trace } = result.cells.guest as { trace: Trace };
  return trace.application_events.map(({ Emit }) => {
    assert.deepEqual(Emit.declaration, { AbiEvent: { module, abi: "Observations", name: "Value" } });
    assert.equal(Emit.values.length, 1);
    return Emit.values[0];
  });
});

console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(events) }, readings: [] }));
