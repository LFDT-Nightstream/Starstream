import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import type { WorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";
import { canonicalJSON, checkedWorkspaceFacts, hasCheckerWarnings, normalize } from "../signatures";

type Accepted = { outcome: "accepted"; warningsPresent: boolean } & ReturnType<typeof checkedWorkspaceFacts>;
type Rejected = { outcome: "rejected"; warningsPresent: boolean; diagnostics: { module: string; code: string }[] };
type NativeResult = Accepted | Rejected | { outcome: "unavailable"; reason: string };
const root = resolve(import.meta.dir, "../../../../..");
const sourceModel = Bun.env.STARSTREAM_SOURCE_MODEL ?? root;
const checkerModel = Bun.env.STARSTREAM_CHECKER_MODEL ?? root;

function native(directory: string): Accepted | Rejected {
  const oracle = Bun.env.STARSTREAM_CHECKED_SIGNATURES_ORACLE ?? join(import.meta.dir, "../.native-oracle");
  const child = Bun.spawnSync([oracle, "--workspace", directory]);
  if (child.exitCode !== 0) throw Error(child.stderr.toString().trim());
  const { observation } = JSON.parse(child.stdout.toString()) as { observation: NativeResult };
  if (observation.outcome === "unavailable") throw Error(observation.reason);
  strictEqual(typeof observation.warningsPresent, "boolean", "Expected native warning presence");
  if (observation.outcome === "rejected") ok(observation.diagnostics.length, "Native checker rejection has no diagnostic");
  return observation;
}

async function krs(directory: string): Promise<Accepted | Rejected> {
  const { loadWorkspaceGraph }: typeof import("../../../../../syntax/module-graph") =
    await import(join(sourceModel, "syntax/module-graph.ts"));
  const { checkGraph }: typeof import("../../../../run") =
    await import(join(checkerModel, "typecheck/run.ts"));
  const result = checkGraph(loadWorkspaceGraph(directory));
  const warningsPresent = hasCheckerWarnings(result.cells.warnings);
  if (result.class === "finished") {
    return { outcome: "accepted", warningsPresent, ...checkedWorkspaceFacts(result as Parameters<typeof checkedWorkspaceFacts>[0]) };
  }
  strictEqual(result.class, "refused");
  strictEqual(result.cells.outcome, "rejected");
  deepStrictEqual(result.cells.typed_module_graph, { Modules: { entries: [], modules: [] } });
  const diagnostics = result.cells.module_diagnostics as { Body: { module: string; reason: string } }[];
  ok(diagnostics.length, "KRS checker rejection has no diagnostic");
  strictEqual(result.reason, diagnostics[0].Body.reason);
  return {
    outcome: "rejected",
    warningsPresent,
    diagnostics: diagnostics.map(({ Body: { module, reason } }) => {
      switch (reason) {
        case "call-argument-type": return { module, code: "E0031" };
        case "unsigned-negation": return { module, code: "E0005" };
        default: throw Error("No matching native diagnostic family for " + reason);
      }
    }),
  };
}

async function observe(request: { protocol: string; inputs: WorkspaceFixture }, side: string) {
  const { protocol, inputs } = request;
  const { entry_path, source, workspace, fixture_paths, fixture_sources } = inputs;
  if (protocol !== "kink-implementation/6" || !workspace || fixture_paths.length !== fixture_sources.length) {
    throw Error("Expected a complete original multifile Wasm checker fixture");
  }
  const paths = [entry_path, ...fixture_paths];
  const sources = [source, ...fixture_sources];
  if (new Set(paths).size !== paths.length) throw Error("Duplicate fixture path");
  const directory = await mkdtemp(join(tmpdir(), "starstream-wasm-workspace-check-"));
  try {
    for (const [index, path] of paths.entries()) {
      if (path.includes("\\") || path.split("/").some(part => part === "" || part === "." || part === "..")) {
        throw Error("Invalid fixture path " + path);
      }
      const file = join(directory, path);
      await mkdir(dirname(file), { recursive: true });
      await Bun.write(file, Buffer.from(sources[index].$hex, "hex"));
    }
    if (side !== "native" && side !== "krs") throw Error("Expected the native or krs observer");
    const result = side === "native" ? native(directory) : await krs(directory);
    if (result.outcome === "rejected") return result;
    return {
      outcome: result.outcome,
      warningsPresent: result.warningsPresent,
      entries: result.entries.toSorted(),
      modules: result.modules
        .map(({ id, facts }) => ({ id, facts: normalize(facts) }))
        .toSorted((a, b) => a.id.localeCompare(b.id)),
    };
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
