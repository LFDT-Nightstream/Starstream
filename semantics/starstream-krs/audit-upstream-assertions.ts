import { join } from "node:path";
import { parseArgs } from "node:util";

type ReportHeader = {
  lock: { status: string };
  spec: { digest: string; files: { name: string; sha256: string }[] };
  k_rust_revision: string;
  programs: { id: string }[];
};
type Comparison = ReportHeader & {
  rows: { program: string; views: { view: string; required: boolean; verdict: string }[] }[];
};
type Query = ReportHeader & {
  refuted_claims: unknown[];
  mismatches: unknown[];
  rows: { program: string; pattern: string; claimed: boolean; answer: string; claim: string }[];
};
type Obligation = {
  id: string;
  status: string;
  native_defect?: { case: string; expectation: string; message_contains: string };
};
type Suite = { path: string; tests: { name: string; evidence: string[] }[] };

function requireEvidence(condition: unknown, message: string): asserts condition {
  if (!condition) throw new Error(message);
}

async function readToml<T>(path: string): Promise<T> {
  return Bun.TOML.parse(await Bun.file(path).text()) as T;
}

const usage = "Usage: bun audit-upstream-assertions.ts <comparison.json> <query.json> [--show-missing]";
const { values, positionals } = parseArgs({
  options: { "show-missing": { type: "boolean" }, help: { type: "boolean", short: "h" } },
  allowPositionals: true,
});
if (values.help) {
  console.log(usage);
  process.exit(0);
}
if (positionals.length !== 2) {
  console.error(usage);
  process.exit(2);
}

const workspace = import.meta.dir;
const corpus = join(workspace, "integration", "kink");
const docs = join(workspace, "docs");
const [comparison, query, manifest, inventory, census, mapping] = await Promise.all([
  Bun.file(positionals[0]).json() as Promise<Comparison>,
  Bun.file(positionals[1]).json() as Promise<Query>,
  readToml<{ program: { id: string }[] }>(join(corpus, "FLOW.toml")),
  readToml<{ obligation: Obligation[] }>(join(docs, "parity-inventory.toml")),
  readToml<{ suite: { source: string; passed: string[] }[] }>(join(docs, "native-test-census.toml")),
  readToml<{ suite: Suite[] }>(join(docs, "upstream-assertions.toml")),
]);
const reports = [comparison, query];
requireEvidence(reports.every(({ lock }) => lock.status === "unchanged"),
  "Expected current locked comparison and query reports");
requireEvidence(comparison.spec.digest === query.spec.digest, "Reports describe different definitions");
requireEvidence(comparison.k_rust_revision === query.k_rust_revision, "Reports use different k-rust builds");

const definition = Bun.file(join(corpus, "definition.k"));
const digest = new Bun.CryptoHasher("sha256").update(await definition.arrayBuffer()).digest("hex");
const fingerprint = query.spec.files.find(({ name }) => name === "definition.k");
requireEvidence(fingerprint?.sha256 === digest, "Reports use an earlier emitted definition");

const programs = new Set(manifest.program.map(({ id }) => id));
for (const report of reports) {
  const reported = new Set(report.programs.map(({ id }) => id));
  requireEvidence(programs.symmetricDifference(reported).size === 0,
    "The reports must cover the complete current corpus");
}
requireEvidence(!query.refuted_claims.length && !query.mismatches.length,
  "The query reports refuted claims or changed evidence");
const claims = query.rows.filter(({ claimed }) => claimed);
const unproven = claims.filter(({ answer, claim }) => answer !== "hit" || claim !== "holds");
requireEvidence(!unproven.length,
  `${unproven.length} unproven expectations, starting with ${unproven[0]?.pattern} on ${unproven[0]?.program}`);

function agreedPrograms(projection: string): Set<string> {
  return new Set(comparison.rows
    .filter(({ views }) => views.some(({ view, required, verdict }) =>
      view === projection && required && verdict === "equal"))
    .map(({ program }) => program));
}

const proven = agreedPrograms("execution").intersection(new Set(claims.map(({ program }) => program)));
const defectSnapshots = agreedPrograms("native-defect");
const defects = inventory.obligation.filter((row) => row.native_defect !== undefined);
const defectCases = new Set(defects.map((row) => row.native_defect!.case));
requireEvidence(defectCases.size === defects.length && defectCases.symmetricDifference(defectSnapshots).size === 0,
  "The locked native defect snapshots must match the recorded defect cases");
for (const { id, status, native_defect: defect } of defects) {
  const { case: caseId, expectation, message_contains: text } = defect!;
  const snapshot: { answer: string; message: string } = await Bun.file(
    join(corpus, "snapshots", "native-defect", `${caseId}.json`),
  ).json();
  requireEvidence(status === "native-defect"
    && claims.some(({ program, pattern }) => program === caseId && pattern === expectation)
    && snapshot.answer === "rejected" && snapshot.message.includes(text),
    `${id} needs a native defect snapshot and a KRS expectation`);
  console.log(`${id}  confirmed native defect with a KRS specification witness`);
}

const passing = new Set(census.suite.flatMap(({ source, passed }) => passed.map((name) => `${source}::${name}`)));
for (const { path, tests } of mapping.suite) {
  const cases = new Set(tests.flatMap(({ evidence }) => evidence));
  const incomplete: { name: string; missing: Set<string> }[] = [];
  for (const { name, evidence } of tests) {
    requireEvidence(passing.has(`${path}::${name}`), `No current native pass for ${path}::${name}`);
    const missing = new Set(evidence).difference(proven);
    if (!evidence.length || missing.size) incomplete.push({ name, missing });
  }
  console.log(`${path}  ${tests.length - incomplete.length}/${tests.length} mapped tests · ${cases.intersection(proven).size}/${cases.size} case witnesses`);
  if (values["show-missing"]) {
    for (const { name, missing } of incomplete) {
      console.log(`  ${name}`);
      if (!missing.size) console.log("    No mapped case");
      for (const caseId of [...missing].sort()) console.log(`    ${caseId}`);
    }
  }
}
