import assert from "node:assert/strict";
import { join } from "node:path";
import { oraclePath, provenance } from "../../../../../../../interpret/kink/disclosure-execution/provenance";
import { loadModuleGraph } from "../../../../../../../syntax/module-graph";
import { type WorkspaceFixture, withWorkspaceFixture } from "../../../../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../../../../run";

const cases = new Set(["catchall-mixed-widths.star", "catchall-shared-widths.star", "separate-constructors-mixed-widths.star"]);
const frozenChecker = "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754";
const witness = '\nabi Observations { event Value(value: i64); }\n\ntest "Observe" {\n    emit Value(choose());\n}\n';
const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: Pick<WorkspaceFixture, "source" | "entry_path"> & { test_name: string };
};
assert.equal(protocol, "kink-implementation/6");
const name = inputs.entry_path;
assert.ok(cases.has(name));
assert.equal(inputs.test_name, "Observe");
const bytes = Buffer.from(inputs.source.$hex, "hex");
const original = Buffer.from(await Bun.file(join(import.meta.dir, "..", "fixtures", name)).bytes());
assert.deepEqual(bytes, Buffer.concat([original, Buffer.from(witness)]));
assert.deepEqual(bytes, Buffer.from(await Bun.file(join(import.meta.dir, "fixtures", name)).bytes()));

async function native(root: string, entry: string) {
  const checker = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  const runtime = Bun.env.STARSTREAM_DISCLOSURE_NATIVE;
  assert.ok(checker, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen module checker");
  assert.ok(runtime, "Set STARSTREAM_DISCLOSURE_NATIVE to the pinned disclosure observer directory");
  const checkerSha256 = Bun.CryptoHasher.hash("sha256", await Bun.file(checker).bytes(), "hex");
  assert.equal(checkerSha256, frozenChecker);
  const runtimeProvenance = await provenance(runtime);
  assert.deepEqual(await Bun.file(join(runtime, "provenance.json")).json(), runtimeProvenance);

  const checked = Bun.spawnSync([checker, entry, root]);
  assert.equal(checked.exitCode, 0, checked.stderr.toString());
  const { diagnostics } = JSON.parse(checked.stdout.toString()) as { diagnostics: unknown[] };

  const result = Bun.spawnSync([oraclePath(runtime), entry, "test", inputs.test_name]);
  const stderr = result.stderr.toString().trim();
  const panic = stderr.match(/^thread 'main' \(\d+\) panicked at ([^\n]+):\n([^\n]+)/);
  let lowering;
  if (result.exitCode === 0) {
    const { events } = JSON.parse(result.stdout.toString()) as { events: number[] };
    lowering = { kind: "executed", events };
  } else if (panic) {
    lowering = { kind: "panic", exit: result.exitCode, location: panic[1], message: panic[2] };
  } else {
    assert.match(stderr, /^Error: failed to compile program: \[/);
    lowering = { kind: "compile-error", exit: result.exitCode, stderr };
  }

  return { checker_sha256: checkerSha256, runtime: runtimeProvenance, diagnostics, lowering };
}

function krs(root: string, entry: string) {
  const { class: endClass, reason, cells } = checkGraph(loadModuleGraph(entry, root));
  const { outcome, module_diagnostics } = cells;
  return {
    class: endClass, outcome, reason, diagnostics: module_diagnostics,
    checked_graph_cell: cells.typed_module_graph,
  };
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const observed = await withWorkspaceFixture({
  ...inputs, workspace: false, fixture_paths: [], fixture_sources: [],
}, mode === "--native" ? native : krs);
const source_sha256 = Bun.CryptoHasher.hash("sha256", bytes, "hex");
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify({ source_sha256, ...observed }) }, readings: [] }));
