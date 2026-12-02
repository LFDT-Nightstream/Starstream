import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { join, resolve } from "node:path";
import { observeNativeCheck } from "../../../../native-diagnostic";

type Inputs = { entry_path: string; source: { $hex: string } };
type BodyDiagnostic = { Body: { module: string; reason: string } };

const model = resolve(import.meta.dir, "../../../../../..");
const codes = new Map([
  ["unbound-name", "E0001"],
  ["explicit-disclosure-required", "E0045"],
  ["call-argument-type", "E0031"],
]);

function nativeDiagnostics({ entry_path, source }: Inputs): string[] {
  const result = observeNativeCheck(Buffer.from(source.$hex, "hex").toString("utf8"), entry_path);
  if (result.end === "final") return [];
  strictEqual(result.end, "rejected");
  ok(result.refused);
  return result.refused.reason.split("|").map(value => {
    const family = /^type:entry:(E\d{4})$/.exec(value);
    ok(family, "Expected a native type diagnostic");
    return family[1];
  });
}

async function graphDiagnostics(inputs: Inputs): Promise<string[]> {
  const source = Bun.env.STARSTREAM_SOURCE_MODEL ?? model;
  const checker = Bun.env.STARSTREAM_CHECKER_MODEL ?? model;
  const { loadFixtureGraph }: typeof import("../../../../../../syntax/kink/workspace-fixture") =
    await import(join(source, "syntax/kink/workspace-fixture.ts"));
  const { checkGraph }: typeof import("../../../../../run") = await import(join(checker, "typecheck/run.ts"));
  const graph = await loadFixtureGraph({ ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] });
  const result = checkGraph(graph);
  const diagnostics = result.cells.module_diagnostics as BodyDiagnostic[];
  if (result.class === "finished") {
    strictEqual(result.cells.outcome, "completed");
    deepStrictEqual(diagnostics, []);
    return [];
  }
  strictEqual(result.class, "refused");
  strictEqual(result.cells.outcome, "rejected");
  ok(diagnostics.length > 0, "Expected recovered body diagnostics");
  deepStrictEqual(result.cells.typed_module_graph, { Modules: { entries: [], modules: [] } });
  strictEqual(result.reason, diagnostics[0].Body.reason);
  return diagnostics.map(({ Body }) => {
    strictEqual(Body.module, inputs.entry_path);
    const family = codes.get(Body.reason);
    ok(family, "Unexpected checker diagnostic " + Body.reason);
    return family;
  });
}

try {
  const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: Inputs };
  strictEqual(protocol, "kink-implementation/6");
  const diagnostics = Bun.argv.includes("--native") ? nativeDiagnostics(inputs) : await graphDiagnostics(inputs);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(diagnostics) }, readings: [] }));
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
}
