import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { interpretProgram } from "../../run";
import { oraclePath, provenance } from "../disclosure-execution/provenance";

const cases = {
  "irrefutable-exec.star": { label: "Irrefutable fallback stays unreachable", events: [11, 7, 12, 8] },
  "scalar-exec.star": { label: "Scalar fallback stays unreachable", events: [11, 12, 14, 43] },
} as const;
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: Pick<WorkspaceFixture, "source"> & { entry_path: keyof typeof cases; test_name: string };
};
assert.equal(protocol, "kink-implementation/6");
const entry = inputs.entry_path;
assert.ok(Object.hasOwn(cases, entry));
const { label } = cases[entry];
assert.equal(inputs.test_name, label);
const source = await Bun.file(join(import.meta.dir, "fixtures", entry)).bytes();
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), Buffer.from(source));
const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");

async function nativeEvents(_root: string, path: string) {
  const directory = Bun.env.STARSTREAM_LET_ELSE_GUEST_NATIVE;
  assert.ok(directory, "Set STARSTREAM_LET_ELSE_GUEST_NATIVE to the frozen scalar-event observer");
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), await provenance(directory));
  const result = Bun.spawnSync([oraclePath(directory), path, "test", label]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return (JSON.parse(result.stdout.toString()) as { events: number[] }).events;
}

function checkedEvents(root: string, path: string) {
  const graph = elaborateGraph(loadModuleGraph(path, root));
  const result = interpretProgram(graph, [{ RunTest: { module: entry, index: 0 } }], entry);
  assert.equal(result.class, "finished", result.reason);
  assert.equal(result.cells.outcome, "completed");
  const { trace } = result.cells.guest as { trace: { application_events: { Emit: {
    declaration: unknown;
    values: number[];
  } }[] } };
  return trace.application_events.map(({ Emit }) => {
    assert.deepEqual(Emit.declaration, { AbiEvent: { module: entry, abi: "Observations", name: "Value" } });
    assert.equal(Emit.values.length, 1);
    return Emit.values[0];
  });
}

const events = await withWorkspaceFixture({
  source: inputs.source, entry_path: entry, workspace: false, fixture_paths: [], fixture_sources: [],
}, mode === "--native" ? nativeEvents : checkedEvents);
assert.deepEqual(events, cases[entry].events);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(events) }, readings: [] }));
