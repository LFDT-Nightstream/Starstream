import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

type Request = { protocol: string; inputs: { entry_path: string; source: { $hex: string } } };
type Diagnostic = { Body: { module: string; reason: string } };
type Native = { outcome: "accepted" } | { outcome: "rejected"; codes: string[] } | { outcome: "unavailable"; reason: string };

const model = resolve(import.meta.dir, "../../../../..");
const nativeOracle = Bun.env.STARSTREAM_CHECKED_SIGNATURES_ORACLE ?? join(model,
  "typecheck/diagnostics-kink/wasm-upstream/checked-signatures/.native-oracle");
const codes = new Map([
  ["abi-method-not-found", "E0048"],
  ["call-argument-count", "E0030"],
  ["call-argument-type", "E0031"],
  ["return-mismatch", "E0009"],
]);

function nativeDiagnostics(entry: string): string[] {
  const result = Bun.spawnSync([nativeOracle, entry]);
  if (result.exitCode !== 0) throw Error(result.stderr.toString().trim());
  const { observation } = JSON.parse(result.stdout.toString()) as { observation: Native };
  if (observation.outcome === "unavailable") throw Error(observation.reason);
  return observation.outcome === "accepted" ? [] : observation.codes;
}

async function krsDiagnostics(entry: string, directory: string, module: string): Promise<string[]> {
  const source = Bun.env.STARSTREAM_SOURCE_MODEL ?? model;
  const checker = Bun.env.STARSTREAM_CHECKER_MODEL ?? model;
  const { loadModuleGraph }: typeof import("../../../../../syntax/module-graph") =
    await import(join(source, "syntax/module-graph.ts"));
  const { checkGraph }: typeof import("../../../../run") = await import(join(checker, "typecheck/run.ts"));
  const result = checkGraph(loadModuleGraph(entry, directory));
  const diagnostics = result.cells.module_diagnostics as Diagnostic[];
  if (result.class === "finished") {
    strictEqual(result.cells.outcome, "completed");
    ok(result.cells.typed_module_graph);
    deepStrictEqual(diagnostics, []);
    return [];
  }
  strictEqual(result.class, "refused");
  strictEqual(result.cells.outcome, "rejected");
  ok(diagnostics.length > 0, "Expected recovered UTXO body diagnostics");
  deepStrictEqual(result.cells.typed_module_graph, { Modules: { entries: [], modules: [] } });
  strictEqual(result.reason, diagnostics[0].Body.reason);
  return diagnostics.map(({ Body }) => {
    strictEqual(Body.module, module);
    const code = codes.get(Body.reason);
    ok(code, `Unrecognized ABI conformance diagnostic ${Body.reason}`);
    return code;
  });
}

async function observe(request: Request) {
  const { entry_path: name, source } = request.inputs;
  if (request.protocol !== "kink-implementation/6" || !/^[a-z][a-z0-9_-]*\.star$/.test(name)) {
    throw Error("Expected a single original or scoped UTXO ABI fixture");
  }
  const directory = await mkdtemp(join(tmpdir(), "starstream-utxo-abi-recovery-"));
  try {
    const entry = join(directory, name);
    await Bun.write(entry, Buffer.from(source.$hex, "hex"));
    if (Bun.argv[2] === "native") return nativeDiagnostics(entry);
    if (Bun.argv[2] === "krs") return await krsDiagnostics(entry, directory, name);
    throw Error("Expected the native or krs observer");
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

try {
  const diagnostics = await observe(JSON.parse(await Bun.stdin.text()) as Request);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(diagnostics) }, readings: [] }));
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
}
