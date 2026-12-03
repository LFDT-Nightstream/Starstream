import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { canonicalJSON, checkedFacts, normalize } from "../../../diagnostics-kink/wasm-upstream/checked-signatures/signatures";

type KnownFacts = Parameters<typeof normalize>[0];
type Accepted = { outcome: "accepted"; facts: KnownFacts };
type Rejected = { outcome: "rejected"; codes: string[] };
type Native = Accepted | Rejected | { outcome: "unavailable"; reason: string };
type Request = { protocol: string; inputs: { entry_path: string; source: { $hex: string } } };

const root = resolve(import.meta.dir, "../../../..");
const diagnosticCodes = new Map([
  ["unknown-parameter-type", "E0011"],
  ["call-argument-type", "E0031"],
  ["return-mismatch", "E0009"],
  ["missing-return", "E0010"],
  ["unsigned-negation", "E0005"],
]);

function native(entry: string): Accepted | Rejected {
  const oracle = Bun.env.STARSTREAM_CHECKED_SIGNATURES_ORACLE ?? join(root,
    "typecheck/diagnostics-kink/wasm-upstream/checked-signatures/.native-oracle");
  const child = Bun.spawnSync([oracle, entry]);
  if (child.exitCode !== 0) throw Error(child.stderr.toString().trim());
  const { observation } = JSON.parse(child.stdout.toString()) as { observation: Native };
  if (observation.outcome === "unavailable") throw Error(observation.reason);
  return observation;
}

async function krs(entry: string, name: string): Promise<Accepted | Rejected> {
  const source = Bun.env.STARSTREAM_SOURCE_MODEL ?? root;
  const checker = Bun.env.STARSTREAM_CHECKER_MODEL ?? root;
  const { loadModuleGraph }: typeof import("../../../../syntax/module-graph") = await import(join(source, "syntax/module-graph.ts"));
  const { checkGraph }: typeof import("../../../run") = await import(join(checker, "typecheck/run.ts"));
  const result = checkGraph(loadModuleGraph(entry));
  if (result.class === "finished") {
    deepStrictEqual(result.cells.module_diagnostics, []);
    return { outcome: "accepted", facts: checkedFacts(result as Parameters<typeof checkedFacts>[0]) };
  }
  strictEqual(result.class, "refused");
  strictEqual(result.cells.outcome, "rejected");
  deepStrictEqual(result.cells.typed_module_graph, { Modules: { entries: [], modules: [] } });
  const diagnostics = result.cells.module_diagnostics as { Body: { module: string; reason: string } }[];
  ok(diagnostics.length, "Expected recovered checker diagnostics");
  strictEqual(result.reason, diagnostics[0].Body.reason);
  return { outcome: "rejected", codes: diagnostics.map(({ Body }) => {
    strictEqual(Body.module, name);
    const code = diagnosticCodes.get(Body.reason);
    ok(code, "Unrecognized implementation diagnostic " + Body.reason);
    return code;
  }) };
}

async function observe(request: Request, side: string) {
  const { entry_path: name, source } = request.inputs;
  if (request.protocol !== "kink-implementation/6" || !/^[a-z][a-z0-9_-]*\.star$/.test(name)) {
    throw Error("Expected a single ABI implementation fixture");
  }
  const directory = await mkdtemp(join(tmpdir(), "starstream-abi-implementation-members-"));
  try {
    const entry = join(directory, name);
    await Bun.write(entry, Buffer.from(source.$hex, "hex"));
    if (side !== "native" && side !== "krs") throw Error("Expected the native or krs observer");
    const result = side === "native" ? native(entry) : await krs(entry, name);
    return result.outcome === "accepted" ? { ...result, facts: normalize(result.facts) } : result;
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

try {
  const result = await observe(JSON.parse(await Bun.stdin.text()), Bun.argv[2]);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(result) }, readings: [] }));
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
}
