import assert from "node:assert/strict";
import { parseExactJson } from "../../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import { interpretProgram } from "../../../run";

type Inputs = Pick<WorkspaceFixture, "entry_path" | "source"> & { test_name: string };
type Event = { abi: string; name: string; values: number[] };
type Emit = { Emit: { declaration: { AbiEvent: { module: string; abi: string; name: string } }; values: number[] } };
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.test_name, "Recursive named bindings");
const entry = inputs.entry_path;

function nativeEvents(): Event[] {
  const oracle = Bun.env.STARSTREAM_CROSS_CONTRACT_EMBEDDED_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_CROSS_CONTRACT_EMBEDDED_ORACLE to the pinned embedded-test observer");
  const request = { protocol, inputs: { ...inputs, scalar_events: true } };
  const run = Bun.spawnSync([oracle, "--embedded-test"], { stdin: Buffer.from(JSON.stringify(request)) });
  assert.equal(run.exitCode, 0, run.stderr.toString());
  const result = parseExactJson(run.stdout.toString()) as {
    end: string; cells: { outcome: string; scalar_events: Event[] };
  };
  assert.equal(result.end, "final");
  assert.equal(result.cells.outcome, "returned");
  assert.ok(Array.isArray(result.cells.scalar_events));
  return result.cells.scalar_events;
}

async function krsEvents(): Promise<Event[]> {
  const graph = await loadFixtureGraph({ ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] });
  const program = elaborateGraph(graph);
  const result = interpretProgram(program, [{ RunTest: { module: entry, index: 0 } }], entry);
  assert.equal(result.class, "finished", result.reason);
  assert.equal(result.cells.outcome, "completed");
  const { Returned: returned } = result.cells.guest_outcome as {
    Returned?: { ty: string; value: string; resources: Record<string, unknown> };
  };
  assert.ok(returned);
  assert.equal(returned.ty, "Unit");
  assert.equal(returned.value, "Unit");
  const { trace } = result.cells.guest as { trace: { application_events: Emit[] } };
  return trace.application_events.map(({ Emit: { declaration: { AbiEvent: event }, values } }) => {
    assert.equal(event.module, entry);
    return { abi: event.abi.toLowerCase(), name: event.name.toLowerCase(), values };
  });
}

const events = Bun.argv.includes("--native") ? nativeEvents() : await krsEvents();
const diagnostic = JSON.stringify(events.map(({ abi, name, values }) => ({ abi, name, values })));
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
