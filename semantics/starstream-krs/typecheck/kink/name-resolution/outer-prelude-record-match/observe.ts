import assert from "node:assert/strict";
import { join } from "node:path";
import { oraclePath, provenance } from "../../../../interpret/kink/disclosure-execution/provenance";
import { interpretProgram } from "../../../../interpret/run";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type Diagnostic = { module: string; code: string; kind: string };
type Receipt = {
  revision: string; checkerSha256: string; wasmtimeSha256: string; guest: { events: number[] };
  cases: Record<string, { sha256: string; diagnostics: Diagnostic[] }>;
};
const group = Bun.argv[3] ?? "";
assert.ok(["", "binding", "mixed", "deep"].includes(group));
const corpus = join(import.meta.dir, group);
const receipt = await Bun.file(join(corpus, "NATIVE-RECEIPT.json")).json() as Receipt;
assert.equal(receipt.revision, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");
const diagnosticCodes = new Map([
  ["type-mismatch", "E0008"], ["enum-scrutinee-mismatch", "E0025"],
  ["non-exhaustive-match", "E0027"], ["unreachable-pattern", "E0028"],
  ["refutable-let-pattern", "E0057"],
]);
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: Pick<WorkspaceFixture, "source" | "entry_path">;
};
assert.equal(protocol, "kink-implementation/6");
const name = inputs.entry_path;
const fixture = receipt.cases[name];
assert.ok(Object.hasOwn(receipt.cases, name));
const source = Buffer.from(inputs.source.$hex, "hex");
assert.equal(Bun.CryptoHasher.hash("sha256", source, "hex"), fixture.sha256);
assert.deepEqual(source, Buffer.from(await Bun.file(join(corpus, "fixtures", name)).bytes()));
const guestEntry = new Map([
  ["", "option-outer-record-guest.star"],
  ["binding", "option-record-binding-else-guest.star"],
  ["mixed", "result-mixed-projected-tuple-and-record-guest.star"],
  ["deep", "option-payload-record-guest.star"],
]);
const guest = name === guestEntry.get(group);

function krs(root: string, entry: string) {
  const checked = checkGraph(loadModuleGraph(entry, root));
  const diagnostics = (checked.cells.module_diagnostics as { Body: { module: string; reason: string } }[])
    .map(({ Body: { module, reason } }) => {
      const code = diagnosticCodes.get(reason);
      assert.ok(code, reason);
      return { module, code, kind: "error" };
    });
  if (fixture.diagnostics.length) {
    assert.equal(checked.class, "refused", checked.reason);
    assert.equal(checked.cells.outcome, "rejected");
  } else {
    assert.equal(checked.class, "finished", checked.reason);
    assert.equal(checked.cells.outcome, "completed");
  }
  if (!guest) return { diagnostics, events: [] };
  assert.ok(checked.cells.typed_module_graph);
  const end = interpretProgram(checked.cells.typed_module_graph, [{ RunTest: { module: name, index: 0 } }], name);
  assert.equal(end.class, "finished", end.reason);
  assert.equal(end.cells.outcome, "completed");
  const { trace } = end.cells.guest as { trace: { application_events: { Emit: {
    declaration: unknown; values: number[];
  } }[] } };
  const events = trace.application_events.map(({ Emit }) => {
    assert.deepEqual(Emit.declaration, { AbiEvent: { module: name, abi: "Observations", name: "Value" } });
    assert.equal(Emit.values.length, 1);
    return Emit.values[0];
  });
  return { diagnostics, events };
}

async function native(root: string, entry: string) {
  const checker = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(checker);
  assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(checker).bytes(), "hex"), receipt.checkerSha256);
  const checked = Bun.spawnSync([checker, entry, root]);
  assert.equal(checked.exitCode, 0, checked.stderr.toString());
  const { diagnostics } = JSON.parse(checked.stdout.toString()) as { diagnostics: Diagnostic[] };
  if (!guest) return { diagnostics, events: [] };
  const directory = Bun.env.STARSTREAM_DISCLOSURE_NATIVE;
  assert.ok(directory);
  const pin = await provenance(directory);
  assert.deepEqual(await Bun.file(join(directory, "provenance.json")).json(), pin);
  assert.equal(pin.binary_sha256, receipt.wasmtimeSha256);
  const result = Bun.spawnSync([oraclePath(directory), entry, "test", "Observe"]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return { diagnostics, events: (JSON.parse(result.stdout.toString()) as { events: number[] }).events };
}

const mode = Bun.argv[2];
assert.ok(mode === "--krs" || mode === "--native");
const { diagnostics, events } = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, mode === "--krs" ? krs : native);
assert.deepEqual(diagnostics, fixture.diagnostics);
assert.deepEqual(events, guest ? receipt.guest.events : []);
const diagnostic = JSON.stringify({ diagnostics: diagnostics.map(({ module, code, kind }) => [module, code, kind]), events });
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
