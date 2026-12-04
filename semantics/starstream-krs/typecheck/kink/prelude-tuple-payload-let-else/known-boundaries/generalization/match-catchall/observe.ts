import assert from "node:assert/strict";
import { join } from "node:path";
import { oraclePath, provenance } from "../../../../../../interpret/kink/disclosure-execution/provenance";
import { interpretProgram } from "../../../../../../interpret/run";
import { runDefinition } from "../../../../../../krs-run";
import { loadModuleGraph } from "../../../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../../../run";

type Diagnostic = { module: string; code: string; kind: string };
const widths = new Map<string, [string, string]>([
  ["catchall-mixed-widths.star", ["Bool", "I64"]],
  ["catchall-shared-widths.star", ["Bool", "Bool"]],
  ["separate-constructors-mixed-widths.star", ["Bool", "I64"]],
]);
const errors = new Map([
  ["scrutinee-error-first.star", ["unbound-name", "E0001"]],
  ["catchall-body-error.star", ["assignment-mismatch", "E0003"]],
]);
const guestFile = "closed-catchall-guest.star";
const receipt = {
  pin: "583a8b2511f3ada84e9d10e2977b357e8bbc468a",
  oracleSha256: "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754",
};
type Use = { kind: "Read" | "Write"; slot: number; site: number; ty: unknown };
type Observation =
  | { Collected: { uses: { Use: Use }[] } }
  | { Rejected: { problem: { $string: string } } }
  | { Unavailable: { reason: string } };

type OptionMember = string | { Variable: { id: number } };
const option = (member: OptionMember) => ({
  Enum: { representation: "Option", variants: [
    { Case: { name: "None", payload: "Unit" } },
    { Case: { name: "Some", payload: { Tuple: { members: { More: { head: member, rest: "End" } } } } } },
  ] },
});
const tuple = (left: string, right: string) => ({
  Tuple: { members: { More: { head: option(left), rest: { More: { head: option(right), rest: "End" } } } } },
});
function optionVariable(ty: unknown): number {
  const { Enum } = ty as ReturnType<typeof option>;
  const [none, some] = Enum.variants;
  assert.deepEqual(none, { Case: { name: "None", payload: "Unit" } });
  const payload = some.Case.payload;
  assert.ok(typeof payload !== "string" && payload);
  const member = payload.Tuple.members.More.head;
  assert.ok(typeof member !== "string" && Number.isSafeInteger(member.Variable.id));
  assert.deepEqual(ty, option(member));
  return member.Variable.id;
}
function sameSlotDistinctUses(uses: Use[]) {
  assert.equal(uses.length, 2);
  const [first, second] = uses;
  assert.equal(first.kind, "Read");
  assert.equal(second.kind, "Read");
  assert.ok(Number.isSafeInteger(first.slot) && Number.isSafeInteger(first.site) && Number.isSafeInteger(second.site));
  assert.equal(first.slot, second.slot);
  assert.notEqual(first.site, second.site);
}

function observeKrs(root: string, path: string, name: string): { diagnostics: Diagnostic[]; events: number[] } {
  const graph = loadModuleGraph(path, root);
  if (name === guestFile) {
    const checked = checkGraph(graph);
    assert.equal(checked.class, "finished", checked.reason);
    assert.equal(checked.cells.outcome, "completed");
    assert.ok(checked.cells.typed_module_graph);
    const end = interpretProgram(checked.cells.typed_module_graph, [{ RunTest: { module: name, index: 0 } }], name);
    assert.equal(end.class, "finished", end.reason);
    assert.equal(end.cells.outcome, "completed");
    const { trace } = end.cells.guest as { trace: { application_events: { Emit: { declaration: unknown; values: number[] } }[] } };
    const events = trace.application_events.map(({ Emit }) => {
      assert.deepEqual(Emit.declaration, { AbiEvent: { module: name, abi: "Observations", name: "Value" } });
      assert.equal(Emit.values.length, 1);
      return Emit.values[0];
    });
    return { diagnostics: [], events };
  }

  const [node] = graph.Modules.modules;
  assert.equal(graph.Modules.modules.length, 1);
  assert.ok(node && "Module" in node && node.Module.imports.$map.length === 0);
  const result = runDefinition("starstream-typecheck", "lexical-schemes",
    "--input", `PGM=${JSON.stringify(node.Module.source)}`, "--input", 'HELPER="choose"');
  const observation = result.cells.observation as Observation;
  const expectedError = errors.get(name);
  if (expectedError) {
    const [reason, code] = expectedError;
    assert.deepEqual(observation, { Rejected: { problem: { $string: reason } } });
    return { diagnostics: [{ module: name, code, kind: "error" }], events: [] };
  }

  const pairWidth = widths.get(name);
  assert.ok(pairWidth && "Collected" in observation, JSON.stringify(observation));
  const uses = observation.Collected.uses.map(({ Use }) => Use);
  const pairUses = uses.slice(-2);
  sameSlotDistinctUses(pairUses);
  assert.deepEqual(pairUses.map(({ ty }) => ty), [tuple(...pairWidth), tuple("I64", "I64")]);
  if (name.startsWith("catchall-")) {
    const bindingUses = uses.slice(0, -2);
    sameSlotDistinctUses(bindingUses);
    assert.notEqual(bindingUses[0].slot, pairUses[0].slot);
    assert.notEqual(optionVariable(bindingUses[0].ty), optionVariable(bindingUses[1].ty));
  } else {
    assert.equal(uses.length, 2);
  }
  return { diagnostics: [], events: [] };
}

async function observeNative(root: string, path: string, name: string): Promise<{ diagnostics: Diagnostic[]; events: number[] }> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen module checker");
  assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(oracle).bytes(), "hex"), receipt.oracleSha256);
  const checked = Bun.spawnSync([oracle, path, root]);
  assert.equal(checked.exitCode, 0, checked.stderr.toString());
  const { diagnostics } = JSON.parse(checked.stdout.toString()) as { diagnostics: Diagnostic[] };
  if (name !== guestFile) return { diagnostics, events: [] };

  const directory = Bun.env.STARSTREAM_DISCLOSURE_NATIVE;
  assert.ok(directory, "Set STARSTREAM_DISCLOSURE_NATIVE to the frozen disclosure observer directory");
  const expected = await provenance(directory);
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), expected);
  const guest = Bun.spawnSync([oraclePath(directory), path, "test", "Observe"]);
  assert.equal(guest.exitCode, 0, guest.stderr.toString());
  return { diagnostics, events: (JSON.parse(guest.stdout.toString()) as { events: number[] }).events };
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Pick<WorkspaceFixture, "source" | "entry_path"> };
assert.equal(protocol, "kink-implementation/6");
const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");
const name = inputs.entry_path;
const recorded = await Bun.file(join(import.meta.dir, "native.json")).json() as typeof receipt & {
  cases: { source: string; sourceSha256: string; diagnostics: Diagnostic[] }[]; guest: { events: number[] };
};
assert.equal(recorded.pin, receipt.pin);
assert.equal(recorded.oracleSha256, receipt.oracleSha256);
const reference = recorded.cases.find(({ source }) => source === name);
assert.ok(reference);
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), reference.sourceSha256);
assert.deepEqual(bytes, Buffer.from(await Bun.file(join(import.meta.dir, "fixtures", name)).bytes()));
const observed = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, (root, path) => mode === "--krs" ? observeKrs(root, path, name) : observeNative(root, path, name));
assert.deepEqual(observed.diagnostics, reference.diagnostics);
assert.deepEqual(observed.events, name === guestFile ? recorded.guest.events : []);
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: JSON.stringify({
    diagnostics: observed.diagnostics.map(({ module, code, kind }) => [module, code, kind]),
    events: observed.events,
  }),
}, readings: [] }));
