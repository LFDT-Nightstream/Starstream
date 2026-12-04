import assert from "node:assert/strict";
import { resolve } from "node:path";
import { packageDirectory, parseExactJson } from "../../../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../../typecheck/run";
import { interpretProgram } from "../../../../run";
import { cases, entry, files } from "../fixture";

type Input = WorkspaceFixture & { test_name: string; test_suite: string };
type Observation = { applicationEventCount: number; utxoOutputCount: number };

function counts(applicationEvents: unknown[], utxoOutputs: unknown[]): Observation {
  return { applicationEventCount: applicationEvents.length, utxoOutputCount: utxoOutputs.length };
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Input };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.test_suite, "starstream-to-wasm/snapshots");
assert.equal(inputs.test_name, "test1");
assert.equal(inputs.workspace, true);
assert.deepEqual([inputs.entry_path, ...inputs.fixture_paths], files);
const sources = [inputs.source, ...inputs.fixture_sources];
assert.equal(sources.length, files.length);
for (const [index, file] of files.entries()) {
  const pinned = Bun.spawnSync(["git", "show",
    `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a:starstream-to-wasm/tests/multifile/cross_contract/${file}`,
  ], { cwd: resolve(packageDirectory, "../..") });
  assert.equal(pinned.exitCode, 0, pinned.stderr.toString());
  assert.deepEqual(pinned.stdout, Buffer.from(sources[index].$hex, "hex"), file);
}

function native(): Observation {
  const oracle = Bun.env.STARSTREAM_CROSS_CONTRACT_EMBEDDED_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_CROSS_CONTRACT_EMBEDDED_ORACLE to the pinned embedded-test observer");
  const request = { protocol, inputs: { ...inputs, scalar_events: true, utxo_outputs: true } };
  const run = Bun.spawnSync([oracle, "--embedded-test"], {
    stdin: Buffer.from(JSON.stringify(request)), stdout: "pipe", stderr: "pipe",
  });
  assert.equal(run.exitCode, 0, run.stderr.toString());
  const result = parseExactJson(run.stdout.toString()) as {
    end: string; cells: { outcome: string; scalar_events?: unknown[]; utxo_outputs?: unknown[] };
  };
  assert.equal(result.end, "final");
  assert.equal(result.cells.outcome, "returned");
  assert.ok(Array.isArray(result.cells.scalar_events), "Missing native application event list");
  assert.ok(Array.isArray(result.cells.utxo_outputs), "Missing native UTXO output list");
  return counts(result.cells.scalar_events, result.cells.utxo_outputs);
}

async function krs(): Promise<Observation> {
  const program = elaborateGraph(await loadFixtureGraph(inputs));
  const result = interpretProgram(program, [cases["anonymous-test"]], entry);
  assert.equal(result.class, "finished", result.reason);
  assert.equal(result.cells.outcome, "completed");
  const { Returned: returned } = result.cells.guest_outcome as {
    Returned?: { ty: string; value: string; resources: Record<string, unknown> };
  };
  assert.ok(returned);
  assert.equal(returned.ty, "Unit");
  assert.equal(returned.value, "Unit");
  const { trace } = result.cells.guest as {
    trace: { application_events: unknown[]; instance_events: Record<string, unknown>[] };
  };
  assert.ok(Array.isArray(trace.application_events));
  assert.ok(Array.isArray(trace.instance_events));
  const created = trace.instance_events.filter(event => "Create" in event);
  assert.equal(Object.keys(returned.resources).length, created.length,
    "The fresh invocation must retain one resource view per created UTXO");
  return counts(trace.application_events, created);
}

const observed = Bun.argv.includes("--native") ? native() : await krs();
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observed) }, readings: [] }));
