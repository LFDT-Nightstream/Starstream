import { cp, mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { checkedFacts, leadingDiagnostic, normalize, canonicalJSON, hasCheckerWarnings } from "./signatures";
import { fixtureCatalog } from "./fixture-catalog";

type Request = { protocol: string; inputs: {
  entry_path: string; source: { $hex: string }; needs_sha256lib: boolean;
} };
type NativeResult =
  | { outcome: "accepted"; facts: Parameters<typeof normalize>[0]; warningsPresent: boolean }
  | { outcome: "rejected"; codes: string[]; warningsPresent: boolean }
  | { outcome: "unavailable"; reason: string };
const root = resolve(import.meta.dir, "../../../..");
const repository = resolve(root, "../..");
const dependencies = "target/wasm32-unknown-unknown/release/sha256lib.wasm";
const sourceModel = Bun.env.STARSTREAM_SOURCE_MODEL ?? root;
const checkerModel = Bun.env.STARSTREAM_CHECKER_MODEL ?? root;

async function native(entry: string) {
  const oracle = Bun.env.STARSTREAM_CHECKED_SIGNATURES_ORACLE ?? join(import.meta.dir, ".native-oracle");
  const child = Bun.spawnSync([oracle, entry]);
  if (child.exitCode !== 0) throw Error(child.stderr.toString().trim());
  const { observation } = JSON.parse(child.stdout.toString()) as { observation: NativeResult };
  if (observation.outcome === "unavailable") throw Error(observation.reason);
  const { warningsPresent } = observation;
  if (typeof warningsPresent !== "boolean") throw Error("Native checker observation is missing warning presence");
  if (observation.outcome === "rejected") {
    if (!observation.codes.length) throw Error("Native checker rejection has no diagnostic");
    return { outcome: "rejected", leadingDiagnostic: observation.codes[0], warningsPresent };
  }
  return { outcome: "admitted", ...normalize(observation.facts), warningsPresent };
}

async function krs(entry: string, directory: string, name: string) {
  const { loadModuleGraph }: typeof import("../../../../syntax/module-graph") =
    await import(join(sourceModel, "syntax/module-graph.ts"));
  const { checkGraph }: typeof import("../../../run") =
    await import(join(checkerModel, "typecheck/run.ts"));
  const end = checkGraph(loadModuleGraph(entry, directory), await fixtureCatalog(name)) as Parameters<typeof checkedFacts>[0];
  const warningsPresent = hasCheckerWarnings(end.cells.warnings);
  if (end.class === "refused") {
    return { outcome: "rejected", leadingDiagnostic: leadingDiagnostic(end), warningsPresent };
  }
  return { outcome: "admitted", ...normalize(checkedFacts(end)), warningsPresent };
}

async function observe(request: Request, side: string) {
  const { entry_path: path, source, needs_sha256lib: needsSha256lib } = request.inputs;
  if (request.protocol !== "kink-implementation/6" ||
      !(needsSha256lib ? path === "inputs/require_hash_preimage.star" : /^[a-z][a-z0-9_]*\.star$/.test(path))) {
    throw Error("Expected an original single-file Wasm checker fixture");
  }
  const directory = await mkdtemp(join(tmpdir(), "starstream-checked-signatures-"));
  try {
    const entry = join(directory, path);
    await mkdir(dirname(entry), { recursive: true });
    await Bun.write(entry, Buffer.from(source.$hex, "hex"));
    if (needsSha256lib) {
      const component = join(directory, dependencies);
      await mkdir(dirname(component), { recursive: true });
      await cp(Bun.env.STARSTREAM_UPSTREAM_SHA256LIB ?? join(repository, dependencies), component);
    }
    if (side === "native") return await native(entry);
    if (side === "krs") return await krs(entry, directory, path);
    throw Error("Expected the native or krs observer");
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

try {
  const facts = await observe(JSON.parse(await Bun.stdin.text()) as Request, Bun.argv[2]);
  console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(facts) }, readings: [] }));
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
}
