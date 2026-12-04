import assert from "node:assert/strict";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../../../syntax/module-graph";
import { withWorkspaceFixture, type WorkspaceFixture } from "../../../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../../../run";

type Diagnostic = { module: string; code: string; kind: string };
type BodyDiagnostic = { Body: { module: string; reason: string } };
type Manifest = {
  starstream: string; native_observer_sha256: string; sha256lib_wasm_sha256: string;
  fixture: { id: string; entry: string; source_sha256: string; needs_sha256lib: boolean;
    native_outcome: "accepted" | "rejected"; native_diagnostics: Diagnostic[] }[];
};
type Inputs = Pick<WorkspaceFixture, "entry_path" | "source"> & { test_name: string; needs_sha256lib?: boolean };

const manifest = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "CASES.toml")).text()) as Manifest;
assert.equal(manifest.starstream, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
assert.equal(protocol, "kink-implementation/6");
const selected = manifest.fixture.find(row => row.id === inputs.test_name);
assert.ok(selected, "Expected an original or independently adapted formal visibility case");
const fixture = selected;
assert.equal(inputs.entry_path, fixture.entry);
assert.equal(inputs.needs_sha256lib ?? false, fixture.needs_sha256lib);

const digest = (bytes: Uint8Array) => Bun.CryptoHasher.hash("sha256", bytes, "hex");
const sourceSha256 = digest(Buffer.from(inputs.source.$hex, "hex"));
assert.equal(sourceSha256, fixture.source_sha256, fixture.id);

const request: WorkspaceFixture = {
  entry_path: inputs.entry_path, source: inputs.source, workspace: false, fixture_paths: [], fixture_sources: [],
};
if (fixture.needs_sha256lib) {
  const path = Bun.env.STARSTREAM_COMPLETION_SHA256LIB;
  assert.ok(path, "Set STARSTREAM_COMPLETION_SHA256LIB to the frozen linked Wasm library");
  const bytes = Buffer.from(await Bun.file(path).bytes());
  assert.equal(digest(bytes), manifest.sha256lib_wasm_sha256);
  request.fixture_paths.push("target/wasm32-unknown-unknown/release/sha256lib.wasm");
  request.fixture_sources.push({ $hex: bytes.toString("hex") });
}

async function observeNative(root: string, entry: string): Promise<Diagnostic[]> {
  const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(oracle, "Set STARSTREAM_MODULE_CHECK_ORACLE to the attested frozen module checker");
  assert.equal(digest(await Bun.file(oracle).bytes()), manifest.native_observer_sha256);
  const result = Bun.spawnSync([oracle, entry, root]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const { diagnostics } = JSON.parse(result.stdout.toString()) as { diagnostics: Diagnostic[] };
  assert.deepEqual(diagnostics, fixture.native_diagnostics, fixture.id);
  assert.equal(diagnostics.length ? "rejected" : "accepted", fixture.native_outcome);
  return diagnostics;
}

function observeGraph(root: string, entry: string): Diagnostic[] {
  const result = checkGraph(loadModuleGraph(entry, root));
  const diagnostics = result.cells.module_diagnostics as BodyDiagnostic[];
  const graph = result.cells.typed_module_graph as { Modules: { entries: string[]; modules: unknown[] } };
  if (result.class === "finished") {
    assert.equal(result.cells.outcome, "completed");
    assert.deepEqual(diagnostics, []);
    assert.deepEqual(graph.Modules.entries, [inputs.entry_path]);
    return [];
  }
  assert.equal(result.class, "refused", result.reason);
  assert.equal(result.cells.outcome, "rejected");
  assert.ok(diagnostics?.length, "Expected an ordered graph diagnostic");
  assert.deepEqual(graph, { Modules: { entries: [], modules: [] } });
  return diagnostics.map(diagnostic => {
    assert.ok("Body" in diagnostic, JSON.stringify(diagnostic));
    const { module, reason } = diagnostic.Body;
    assert.equal(module, inputs.entry_path);
    return { module, code: reason === "explicit-disclosure-required" ? "E0045" : `krs:${reason}`, kind: "error" };
  });
}

const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const diagnostics = await withWorkspaceFixture(request, mode === "--native" ? observeNative : observeGraph);
const verdict = diagnostics.length ? "rejected" : "accepted";
console.log(JSON.stringify({ end: "final", cells: {
  diagnostic: JSON.stringify({ sourceSha256, verdict, diagnostics: diagnostics.map(({module, code, kind}) => [module, code, kind]) }),
}, readings: [] }));
