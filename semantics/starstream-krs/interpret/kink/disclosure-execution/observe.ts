import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { canonicalJSON } from "../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { interpretProgram } from "../../run";
import { assertTestSelector, cases } from "../public-utxo/fixtures";
import { oraclePath, pin, provenance, repository } from "./provenance";

type Declaration = { Declared: { module: string; kind: string; name: string } };
type Storage = { multiplier: number };
type TerminalReading = { Observed: {
  completion: number; handle: number; checkpoint: { Checkpoint: { resource: Declaration; storage: Storage } };
} };
type Trace = { application_events: { Emit: {
  declaration: { AbiEvent: { module: string; abi: string; name: string } }; values: number[];
} }[] };

const inlineCases = [
  "storage_assignment_from_private_local_with_disclose_ok",
  "storage_assignment_from_public_local_without_disclose_ok",
];
const embedded = cases[2];
assert.equal(embedded.id, "three-yields");
const argumentsByCase = [[3, 4], [-8, 3]];

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: Pick<WorkspaceFixture, "entry_path" | "source"> & { test_name?: string };
};
assert.equal(protocol, "kink-implementation/6");
const entry = inputs.entry_path;
const isEmbedded = entry === embedded.entry;

function original(path: string) {
  const result = Bun.spawnSync(["git", "show", `${pin}:${path}`], { cwd: repository });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return result.stdout;
}

function inlineSource(name: string) {
  const tests = original("starstream-compiler/src/typecheck/tests.rs").toString();
  const start = `fn ${name}() {\n    assert_typecheck_snapshot!(\n        r#"\n`;
  const [prefix, isolated] = tests.split(start);
  assert.ok(prefix && isolated && !isolated.includes(start), `Expected original fixture ${name}`);
  const stop = isolated.indexOf('\n        "#');
  assert.ok(stop >= 0);
  const lines = isolated.slice(0, stop).split("\n");
  assert.ok(lines.every(line => line === "" || line.startsWith("        ")));
  return Buffer.from(lines.map(line => line.slice(8)).join("\n") + "\n");
}

if (isEmbedded) {
  assert.equal(inputs.test_name, embedded.label);
  assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), original(`starstream-to-wasm/tests/inputs/${entry}`));
} else {
  const test = inlineCases.find(name => entry === `${name}.star`);
  assert.ok(test);
  assert.ok(!inputs.test_name);
  assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), inlineSource(test), entry);
}

function guest(root: string, path: string) {
  const graph = elaborateGraph(loadModuleGraph(path, root));
  if (isEmbedded) {
    assertTestSelector(graph, embedded);
    const end = interpretProgram(graph, [{ RunTest: { module: entry, index: embedded.index } }], entry);
    assert.equal(end.class, "finished", end.reason);
    assert.equal(end.cells.outcome, "completed");
    const { trace } = end.cells.guest as { trace: Trace };
    const events = trace.application_events.map(({ Emit }) => {
      assert.deepEqual(Emit.declaration.AbiEvent, { module: entry, abi: "Observations", name: "Value" });
      assert.equal(Emit.values.length, 1);
      return Emit.values[0];
    });
    return { events };
  }
  const target = { Declared: { module: entry, kind: "Constructor", name: "Counter::update" } };
  const resource = { Declared: { module: entry, kind: "Utxo", name: "Counter" } };
  return argumentsByCase.map(args => {
    const end = interpretProgram(graph, [{ ConstructResource: { target, arguments: args } }], entry);
    assert.equal(end.class, "finished", end.reason);
    assert.equal(end.cells.outcome, "completed");
    const readings = end.cells.host_terminal_readings as TerminalReading[];
    assert.equal(readings.length, 1);
    const { checkpoint: { Checkpoint }, completion } = readings[0]!.Observed;
    assert.equal(completion, 0);
    assert.deepEqual(Checkpoint.resource, resource);
    assert.equal(typeof Checkpoint.storage.multiplier, "number");
    return { arguments: args, storage: Checkpoint.storage };
  });
}

async function native(_root: string, path: string) {
  const directory = Bun.env.STARSTREAM_DISCLOSURE_EXECUTION_NATIVE;
  assert.ok(directory, "Set STARSTREAM_DISCLOSURE_EXECUTION_NATIVE to the pinned observer directory");
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), await provenance(directory));
  const action = isEmbedded ? ["test", embedded.label] : ["constructor", JSON.stringify(argumentsByCase)];
  const result = Bun.spawnSync([oraclePath(directory), path, ...action]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return JSON.parse(result.stdout.toString());
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const result = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, mode === "--native" ? native : guest);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(result) }, readings: [] }));
