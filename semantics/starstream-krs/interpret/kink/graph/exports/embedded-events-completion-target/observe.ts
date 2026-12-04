import assert from "node:assert/strict";
import { join } from "node:path";
import { interpretProgram } from "../../../../run";
import { assertU64TokenEvent } from "../../../token-host-mint/fixture";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { loadModuleGraph } from "../../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../../typecheck/run";
import { canonicalJSON } from "../../../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { componentEventName, eventIdentity, type EventDeclaration } from "../../../../../typed-ast/event";
import { fixtures } from "../embedded-output-context-completion-target/fixtures";
import { pin, pinnedFile, repository } from "../embedded-output-context-completion-target/provenance";

type Definition = string | { Test?: { description: "Anonymous" | { Named: { value: string } } } };
type CheckedModule = { id: string; program: { Definitions: { definitions: Definition[] } } };
type CheckedGraph = { Modules: { entries: string[]; modules: ({ Module: CheckedModule } | { Linked: CheckedModule })[] } };
type Emission = {
  Emit: { process: { Token?: { id: number } }; declaration: EventDeclaration; values: unknown[] };
};
type Event = { abi: string; name: string; values: { U64: string }[] };
type Receipt = {
  starstream: string; suite: string; wrapper_sha256: string; log_sha256: string;
  environment: { INSTA_UPDATE: string }; passed: string[];
};

const selection = fixtures.find(row => row.entry === "token_attach.star");
assert.ok(selection);
const fixture = selection;
const suite = "starstream-to-wasm/snapshots";
const sourcePath = `starstream-to-wasm/tests/inputs/${fixture.entry}`;
const snapshotPath = `starstream-to-wasm/tests/snapshots/inputs@${fixture.entry}.snap`;
const wrapperPath = "starstream-to-wasm/tests/snapshots.rs";
const logSha256 = "b3d897992f3549e498e4f5820bff8362d5f23c64fc9344ae8c354a17f1ff18c9";
const snapshotSha256 = "05f0a751b4b84a8f9050e9c85b371b1deb194b7a2fe9f4fb34819158232d3dd4";
const hash = (bytes: Buffer) => Bun.CryptoHasher.hash("sha256", bytes, "hex");

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: Pick<WorkspaceFixture, "entry_path" | "source"> & { test_name: string; test_suite: string };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.test_suite, suite);
assert.equal(inputs.entry_path, fixture.entry);
assert.equal(inputs.test_name, fixture.test);
const source = pinnedFile(sourcePath);
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), source);

function u64(value: unknown) {
  assert.ok(typeof value === "string" ||
    (typeof value === "number" && Number.isSafeInteger(value)));
  const integer = String(value);
  assert.match(integer, /^(?:0|[1-9][0-9]*)$/);
  assert.ok(BigInt(integer) <= 0xffff_ffff_ffff_ffffn);
  return { U64: integer };
}

async function nativeEvents(): Promise<Event[]> {
  const baseline = Bun.TOML.parse(await Bun.file(
    join(repository, "semantics/starstream-krs/docs/native-baseline.toml")).text()) as {
    completion_target_snapshot_wrappers: Receipt;
  };
  const receipt = baseline.completion_target_snapshot_wrappers;
  assert.equal(receipt.starstream, pin);
  assert.equal(receipt.suite, suite);
  assert.equal(receipt.environment.INSTA_UPDATE, "no");
  assert.ok(receipt.passed.includes("inputs"));
  assert.equal(receipt.wrapper_sha256, hash(pinnedFile(wrapperPath)));
  assert.equal(receipt.log_sha256, logSha256);

  const snapshot = pinnedFile(snapshotPath);
  assert.equal(hash(snapshot), snapshotSha256);
  const sections = snapshot.toString().split(/^==== (.+?) ====$/m);
  const recorded = (section: string) => {
    const index = sections.findIndex((name, i) => i % 2 === 1 && name === section);
    assert.ok(index >= 1, `Missing snapshot section ${section}`);
    return sections[index + 1];
  };
  const exports = [...recorded("WIT").matchAll(
    /^  @external-id\(("(?:[^"\\]|\\.)*")\)\n  export ([\w-]+): func\(\);$/gm)];
  assert.deepEqual(exports.flatMap(([, name, id]) =>
    JSON.parse(name) === `starstream:test:${fixture.test}` ? [id] : []), [fixture.export]);

  const eventBlock = recorded(`Test: ${fixture.test}`).match(/^\nevents: \[\n([\s\S]*?)^\]\noutputs:/m);
  assert.ok(eventBlock, "Expected the original returning test's event list");
  const events: Event[] = [];
  const event = /    Event \{\n        abi_name: ("(?:[^"\\]|\\.)*"),\n        name: ("(?:[^"\\]|\\.)*"),\n        params: \[\n            U64\(\n                ([0-9]+),\n            \),\n        \],\n    \},\n/y;
  const block = eventBlock[1];
  for (let consumed = 0; consumed < block.length; consumed = event.lastIndex) {
    event.lastIndex = consumed;
    const fields = event.exec(block);
    assert.ok(fields, `Unexpected native scalar event at byte ${consumed}`);
    const [, abi, name, value] = fields;
    events.push({ abi: JSON.parse(abi), name: JSON.parse(name), values: [u64(value)] });
  }
  assert.ok(events.length > 0);
  return events;
}

function checkedEvents(root: string, entry: string): Event[] {
  const graph = elaborateGraph(loadModuleGraph(entry, root)) as CheckedGraph;
  assert.deepEqual(graph.Modules.entries, [fixture.entry]);
  const selected = graph.Modules.modules.map(node => "Module" in node ? node.Module : node.Linked)
    .find(module => module.id === fixture.entry);
  assert.ok(selected);
  const tests = selected.program.Definitions.definitions.flatMap(definition =>
    typeof definition !== "string" && definition.Test ? [definition.Test] : []);
  const declared = tests[fixture.index];
  assert.deepEqual(declared?.description, { Named: { value: fixture.test } });

  const test = { module: selected.id, index: fixture.index };
  const run = interpretProgram(graph, [{ RunTest: test }], selected.id);
  assert.equal(run.class, "finished", run.reason);
  assert.equal(run.cells.outcome, "completed");
  const { Returned: returned } = run.cells.guest_outcome as { Returned?: { ty: string; value: string } };
  assert.equal(returned?.ty, "Unit");
  assert.equal(returned?.value, "Unit");

  const { trace } = run.cells.guest as {
    trace: { instance_events: { Enter?: { target: unknown } }[]; application_events: Emission[] };
  };
  assert.deepEqual(trace.instance_events[0]?.Enter?.target, { EmbeddedTest: test });
  return trace.application_events.map(({ Emit: { process, declaration, values } }) => {
    assert.ok(process.Token, "Expected a token callback emission");
    assert.equal(eventIdentity(declaration).module, selected.id);
    assertU64TokenEvent(graph, declaration);
    assert.equal(values.length, 1);
    return { ...componentEventName(declaration), values: values.map(u64) };
  });
}

const mode = Bun.argv[2];
assert.ok(mode === undefined || mode === "--native");
const events = mode === "--native" ? await nativeEvents() :
  await withWorkspaceFixture({ ...inputs, fixture_paths: [], fixture_sources: [], workspace: false }, checkedEvents);
const observation = { source_sha256: hash(source), test: fixture.test, events };
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(observation) }, readings: [] }));
