import assert from "node:assert/strict";
import { loadFixtureGraph, type WorkspaceFixture, withWorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../run";

type Diagnostic =
  | { At: { diagnostic: Diagnostic } }
  | { Import: { module: string; issue: Record<string, unknown> } }
  | { Signature: { module: string; name: string; reason: string } }
  | { Body: { module: string; reason: string } }
  | { UnknownNamespace: { module: string; name: string } };

type Observation = { module: string; code: string; kind: string };

function normalizeDiagnostic(item: Diagnostic): unknown {
  if ("At" in item) return normalizeDiagnostic(item.At.diagnostic);
  if ("UnknownNamespace" in item) {
    return { module: item.UnknownNamespace.module, code: "E0017", kind: "error" };
  }
  if ("Import" in item) {
    const { module, issue } = item.Import;
    if ("NamespaceAlreadyDefined" in issue) return { module, code: "E0063", kind: "error" };
    if ("TypeAlreadyDefined" in issue) return { module, code: "E0012", kind: "error" };
  }
  if ("Signature" in item) {
    const { module, reason } = item.Signature;
    if (reason === "duplicate-module-namespace") return { module, code: "E0063", kind: "error" };
    if (reason === "unknown-parameter-type") return { module, code: "E0011", kind: "error" };
    if (reason === "function-already-defined") return { module, code: "E0013", kind: "error" };
  }
  if ("Body" in item) {
    const { module, reason } = item.Body;
    if (reason === "unbound-name") return { module, code: "E0001", kind: "error" };
  }
  return item;
}

async function observeNative(inputs: WorkspaceFixture): Promise<Observation[]> {
  const executable = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE;
  assert.ok(executable, "Set STARSTREAM_MODULE_CHECK_ORACLE to the frozen module-check executable");
  assert.equal(
    Bun.CryptoHasher.hash("sha256", await Bun.file(executable).bytes(), "hex"),
    "0a62ce1c2144c7a9ab2cfb525bad81c3191bc593d73996e50857da3516751754",
  );
  return withWorkspaceFixture(inputs, (root, entry) => {
    const result = Bun.spawnSync([executable, entry, root]);
    assert.equal(result.exitCode, 0, result.stderr.toString());
    const { diagnostics } = JSON.parse(result.stdout.toString()) as { diagnostics: Observation[] };
    return diagnostics.map(({ module, code, kind }) => ({ module, code, kind }));
  });
}

async function observeKrs(inputs: WorkspaceFixture): Promise<unknown[]> {
  const checked = checkGraph(await loadFixtureGraph(inputs));
  const diagnostics = checked.cells.module_diagnostics as Diagnostic[];
  assert.ok(Array.isArray(diagnostics));
  if (checked.class === "finished" && checked.cells.outcome === "completed") {
    assert.deepEqual(diagnostics, []);
    return [];
  }
  assert.equal(checked.class, "refused");
  assert.equal(checked.cells.outcome, "rejected");
  if (!diagnostics.length) {
    return [{ reason: checked.cells.reason, diagnostic: checked.cells.module_diagnostic }];
  }
  return diagnostics.map(normalizeDiagnostic);
}

const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: WorkspaceFixture };
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, "main.star");
const mode = Bun.argv[2];
assert.ok(mode === "--native" || mode === "--krs");
const diagnostics = mode === "--native" ? await observeNative(inputs) : await observeKrs(inputs);
const diagnostic = JSON.stringify(diagnostics, (_key, value) =>
  typeof value === "object" && value !== null && !Array.isArray(value)
    ? Object.fromEntries(Object.entries(value).sort(([a], [b]) => a.localeCompare(b))) : value);
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
