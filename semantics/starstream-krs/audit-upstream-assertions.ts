import { basename, dirname, join, relative } from "node:path";
import { parseArgs } from "node:util";
import {
  hasComparisonWitness,
  hasPeerWitness,
  hasQueryWitness,
  loadWitnesses,
  readToml,
  verifyPairedNativeDefects,
  type ComparisonWitness,
  type PairedNativeDefect,
  type PeerWitness,
  type QueryWitness,
} from "./kink-evidence.ts";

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
  paired_native_defect?: PairedNativeDefect;
};
type Suite = { path: string; tests: { name: string; evidence: string[] }[] };
type NativeCensus = {
  starstream: string;
  suite: { id: string; source: string; passed: string[]; failed: string[]; ignored: string[] }[];
  wasm_snapshot: {
    id: string;
    snapshot: string;
    snapshot_status: string;
    sections: string[];
    embedded: { name: string; recorded_outcome: string }[];
  }[];
};
type NativeBaseline = {
  starstream: string;
  boundary: { runtime_e2e: { source: string; passed: string[] } };
};
type StageEvidence = {
  comparison_evidence?: ComparisonWitness[];
  peer_evidence?: PeerWitness[];
  query_evidence?: QueryWitness[];
};
type Migration = {
  baseline: string;
  census: string;
  mapping: {
    native_source: string;
    native_module?: string;
    corpus?: string;
    cases: {
      test: string;
      selector?: string;
      observations?: string[];
      rejection_phase?: string;
      input?: string;
      snapshot?: string;
      embedded?: { name: string; expected: string; observations: string[] }[];
    }[];
  }[];
  observation_evidence?: {
    native_suite: string;
    native_source: string;
    observation: string;
    reference_revision?: string;
    cases: (StageEvidence & { selector: string })[];
  }[];
  module_comparison_evidence?: {
    native_suite: string;
    native_source: string;
    native_module: string;
    corpus: string;
    comparisons: { view: string; implementation: string; selectors: string[] }[];
  }[];
  snapshot_observation_evidence?: {
    section: string;
    observation: string;
    baseline_observation: string;
    cases: (StageEvidence & { fixture: string })[];
  }[];
  embedded_observation_evidence?: {
    observation: string;
    baseline_observation: string;
    recorded_outcome: string;
    cases: (StageEvidence & { fixture: string; test: string })[];
  }[];
};

function requireEvidence(condition: unknown, message: string): asserts condition {
  if (!condition) throw new Error(message);
}

function matchesSuiteSource(suiteSource: string, source: string, selector: string): boolean {
  if (suiteSource === source) return true;
  const module = relative(dirname(suiteSource), source);
  if (basename(suiteSource) !== "lib.rs" || module.startsWith("../") || !module.endsWith(".rs")) return false;
  const prefix = module.replace(/(?:\/mod)?\.rs$/, "").replaceAll("/", "::");
  return selector.startsWith(`${prefix}::`);
}

function nativeSelector(nativeModule: string | undefined, test: string, selector?: string): string {
  return selector ?? (nativeModule ? `${nativeModule}::${test}` : test);
}

async function auditStageEvidence(docs: string, showMissing: boolean) {
  const [migration, inventory, baseline, roadmap] = await Promise.all([
    readToml<Migration>(join(docs, "kink-upstream-migration.toml")),
    readToml<{ corpora: Record<string, string> }>(join(docs, "parity-inventory.toml")),
    readToml<NativeBaseline>(join(docs, "native-baseline.toml")),
    readToml<{ reference_target: { starstream: string } }>(join(docs, "semantics-roadmap.toml")),
  ]);
  const census = await readToml<NativeCensus>(join(docs, migration.census));
  requireEvidence(census.starstream === migration.baseline && baseline.starstream === migration.baseline,
    "Migration, census, and separate native runs must use the same baseline revision");
  const observations = migration.observation_evidence;
  requireEvidence(observations?.length, "Expected authored baseline observation evidence");
  const moduleComparisons = migration.module_comparison_evidence ?? [];
  const snapshotObservations = migration.snapshot_observation_evidence ?? [];
  const embeddedObservations = migration.embedded_observation_evidence ?? [];

  const passed = new Set(census.suite.flatMap(({ id, passed }) => passed.map((selector) => `${id}::${selector}`)));
  const { source: boundarySource, passed: boundarySelectors } = baseline.boundary.runtime_e2e;
  const boundarySuite = `${boundarySource.split("/")[0]}/${basename(boundarySource, ".rs")}`;
  const boundaryPassed = new Set(boundarySelectors.map((selector) => `${boundarySuite}::${selector}`)).difference(passed);
  const suiteSources = new Map([[boundarySuite, boundarySource], ...census.suite.map(({ id, source }) => [id, source] as const)]);
  const mapped = new Set(migration.mapping.flatMap(({ native_source, native_module, cases }) => cases.flatMap(
    ({ selector, test, observations = [] }) => observations.map((observation) =>
      JSON.stringify([native_source, nativeSelector(native_module, test, selector), observation])),
  )));
  const corpusNames = new Set([...observations, ...snapshotObservations, ...embeddedObservations].flatMap(({ cases }) => cases.flatMap(
    ({ comparison_evidence = [], peer_evidence = [], query_evidence = [] }) =>
      [...comparison_evidence, ...peer_evidence, ...query_evidence].map(({ corpus }) => corpus),
  )));
  for (const { corpus } of moduleComparisons) corpusNames.add(corpus);
  const corpora = Object.fromEntries([...corpusNames].map((name) => {
    requireEvidence(Object.hasOwn(inventory.corpora, name), `No registered KINK lock for corpus ${name}`);
    return [name, inventory.corpora[name]];
  }));
  const witnesses = await loadWitnesses(corpora);

  const seen = new Set<string>();
  function checkEvidence(label: string, { comparison_evidence = [], peer_evidence = [], query_evidence = [] }: StageEvidence, outcome?: string) {
    requireEvidence(!seen.has(label), `Duplicate observation evidence for ${label}`);
    requireEvidence(comparison_evidence.length || peer_evidence.length || query_evidence.length,
      `No stage witness for ${label}`);
    for (const witness of comparison_evidence) {
      requireEvidence(hasComparisonWitness(witnesses, witness, outcome),
        `${label} lacks a saved comparison${outcome ? ` with outcome ${outcome}` : ""} for ${witness.corpus}:${witness.view} / ${witness.implementation} on ${witness.program}`);
    }
    for (const witness of peer_evidence) {
      requireEvidence(hasPeerWitness(witnesses, witness),
        `${label} lacks a saved peer check for ${witness.corpus}:${witness.check} / ${witness.subjects.join(", ")} on ${witness.program}`);
    }
    for (const witness of query_evidence) {
      requireEvidence(hasQueryWitness(witnesses, witness),
        `${label} lacks a saved query hit for ${witness.corpus}:${witness.pattern} on ${witness.program}`);
    }
    seen.add(label);
  }

  const linked = new Set<string>();
  let targetObservations = 0;
  for (const { native_suite, native_source, observation, reference_revision, cases } of observations) {
    requireEvidence(cases.length, `No case bindings for ${native_suite} [${observation}]`);
    if (reference_revision) {
      requireEvidence(reference_revision === roadmap.reference_target.starstream,
        `Target observation ${observation} has a mismatched reference revision`);
    }
    const suiteSource = suiteSources.get(native_suite);
    for (const { selector, ...evidence } of cases) {
      const nativeTest = `${native_suite}::${selector}`;
      const label = `${nativeTest} [${observation}]`;
      if (!reference_revision) {
        requireEvidence(passed.has(nativeTest) || boundaryPassed.has(nativeTest), `No passing baseline selector ${nativeTest}`);
      }
      requireEvidence(suiteSource && matchesSuiteSource(suiteSource, native_source, selector),
        `The source ${native_source} does not belong to ${nativeTest}`);
      requireEvidence(mapped.has(JSON.stringify([native_source, selector, observation])),
        `No migration observation for ${label} in ${native_source}`);
      checkEvidence(label, evidence);
      if (reference_revision) targetObservations++;
      else linked.add(nativeTest);
    }
  }

  let acceptedParserInputs = 0;
  let rejectedParserInputs = 0;
  let normalizedParserAsts = 0;
  const packageDirectory = dirname(docs);
  for (const { native_suite, native_source, native_module, corpus, comparisons } of moduleComparisons) {
    const suiteSource = suiteSources.get(native_suite);
    const corpusPath = relative(packageDirectory, join(packageDirectory, "../..", dirname(corpora[corpus])));
    const moduleMappings = migration.mapping.filter((row) =>
      row.native_source === native_source && row.native_module === native_module && row.corpus === corpusPath);
    requireEvidence(moduleMappings.length, `No migration module ${native_module} from ${native_source} in ${corpus}`);
    requireEvidence(comparisons.length, `No saved comparison bindings for ${native_module}`);
    for (const { view, implementation, selectors } of comparisons) {
      requireEvidence(selectors.length, `No selectors for ${native_module} [${view}]`);
      for (const selector of selectors) {
        const nativeTest = `${native_suite}::${selector}`;
        const label = `${nativeTest} [${view}]`;
        requireEvidence(passed.has(nativeTest), `No passing baseline selector ${nativeTest}`);
        requireEvidence(suiteSource && matchesSuiteSource(suiteSource, native_source, selector) && selector.startsWith(`${native_module}::`),
          `The selector ${nativeTest} does not belong to ${native_module} in ${native_source}`);
        const cases = moduleMappings.flatMap(({ cases }) => cases.filter((entry) =>
          nativeSelector(native_module, entry.test, entry.selector) === selector && entry.observations?.includes(view)));
        requireEvidence(cases.length === 1, `Expected one migration observation for ${label} in ${corpus}`);
        const outcome = cases[0].rejection_phase ? "rejected" : "final";
        checkEvidence(label, { comparison_evidence: [{ corpus, view, program: selector, implementation }] }, outcome);
        linked.add(nativeTest);
        if (view === "ast") normalizedParserAsts++;
        if (view === "acceptance") {
          if (outcome === "rejected") rejectedParserInputs++;
          else acceptedParserInputs++;
        }
      }
    }
  }

  const snapshots = new Map(census.wasm_snapshot.map((snapshot) => [snapshot.id, snapshot]));
  const mappedSnapshots = new Map(migration.mapping
    .filter(({ native_source }) => native_source === "starstream-to-wasm/tests/snapshots.rs")
    .flatMap(({ cases }) => cases.filter(({ input }) => input !== undefined).map((entry) => [entry.input, entry] as const)));

  function snapshotProvenance(fixture: string) {
    const snapshot = snapshots.get(fixture);
    const mapping = mappedSnapshots.get(fixture);
    requireEvidence(snapshot?.snapshot_status === "matched", `No matched baseline Wasm snapshot for ${fixture}`);
    requireEvidence(mapping && mapping.snapshot === snapshot.snapshot, `Migration does not map the baseline Wasm snapshot for ${fixture}`);
    return { snapshot, mapping };
  }

  const linkedSnapshots = new Set<string>();
  for (const { section, observation, baseline_observation, cases } of snapshotObservations) {
    requireEvidence(cases.length, `No Wasm fixture bindings for ${observation}`);
    for (const { fixture, ...evidence } of cases) {
      const { snapshot, mapping } = snapshotProvenance(fixture);
      requireEvidence(snapshot.sections.includes(section), `Baseline Wasm snapshot for ${fixture} has no ${section} section`);
      requireEvidence(mapping.observations?.includes(baseline_observation),
        `No migration observation ${baseline_observation} for ${fixture}`);
      checkEvidence(`Wasm snapshot ${fixture} / ${section} [${observation}]`, evidence);
      linkedSnapshots.add(fixture);
    }
  }

  const linkedEmbedded = new Set<string>();
  for (const { observation, baseline_observation, recorded_outcome, cases } of embeddedObservations) {
    requireEvidence(cases.length, `No embedded test bindings for ${observation}`);
    for (const { fixture, test, ...evidence } of cases) {
      const { snapshot, mapping } = snapshotProvenance(fixture);
      const selector = `${fixture}#${test}`;
      const nativeTest = snapshot.embedded.find(({ name }) => name === test);
      const mappedTest = mapping.embedded?.find(({ name }) => name === test);
      requireEvidence(nativeTest?.recorded_outcome === recorded_outcome, `No baseline embedded test outcome ${recorded_outcome} for ${selector}`);
      requireEvidence(mappedTest?.expected === recorded_outcome && mappedTest.observations.includes(baseline_observation),
        `No migration observation ${baseline_observation} for ${selector}`);
      checkEvidence(`Embedded test ${selector} [${observation}]`, evidence);
      linkedEmbedded.add(selector);
    }
  }

  const failed = census.suite.reduce((count, suite) => count + suite.failed.length, 0);
  const ignored = census.suite.reduce((count, suite) => count + suite.ignored.length, 0);
  const embedded = new Set(census.wasm_snapshot.flatMap(({ id, embedded }) => embedded.map(({ name }) => `${id}#${name}`)));
  const missing = passed.difference(linked);
  const boundaryMissing = boundaryPassed.difference(linked);
  console.log(`Saved KINK stage evidence · Starstream baseline ${census.starstream.slice(0, 12)}`);
  console.log(`${seen.size} validated observation links · saved KINK corpora checked ${corpusNames.size}`);
  console.log(`${passed.size - missing.size}/${passed.size} passing Rust selectors have a stage link · missing links ${missing.size}`);
  if (moduleComparisons.length) {
    console.log(`Parser evidence · ${acceptedParserInputs} accepted inputs · ${rejectedParserInputs} intentionally rejected inputs · ${normalizedParserAsts} normalized ASTs`);
  }
  console.log(`${boundaryPassed.size - boundaryMissing.size}/${boundaryPassed.size} separately recorded boundary passes have a stage link · missing links ${boundaryMissing.size}`);
  console.log(`${targetObservations} scoped observations linked at Starstream target ${roadmap.reference_target.starstream.slice(0, 12)}`);
  console.log(`Baseline census · ${census.suite.length} Rust suites · ${failed} failed · ${ignored} ignored`);
  console.log(`${linkedSnapshots.size}/${snapshots.size} Wasm snapshot fixtures have a fixture-level stage link`);
  console.log(`${linkedEmbedded.size}/${embedded.size} embedded Wasm test selectors have a stage link`);
  console.log("Stage links cover their named observations. Current whole-corpus verification uses fresh locked reports.");
  if (showMissing) {
    console.log("Missing census links");
    for (const selector of [...missing].sort()) console.log(`  ${selector}`);
    console.log("Missing separate boundary links");
    for (const selector of [...boundaryMissing].sort()) console.log(`  ${selector}`);
    console.log("Wasm snapshot fixtures without a stage link");
    for (const fixture of [...new Set(snapshots.keys()).difference(linkedSnapshots)].sort()) console.log(`  ${fixture}`);
    console.log("Embedded Wasm test selectors without a stage link");
    for (const selector of [...embedded.difference(linkedEmbedded)].sort()) console.log(`  ${selector}`);
  }
}

const usage = [
  "Usage: bun audit-upstream-assertions.ts <comparison.json> <query.json> [--show-missing]",
  "       bun audit-upstream-assertions.ts --stage-evidence [--show-missing]",
  "       bun audit-upstream-assertions.ts --paired-native-defects",
].join("\n");
const { values, positionals } = parseArgs({
  options: {
    "show-missing": { type: "boolean" },
    "stage-evidence": { type: "boolean" },
    "paired-native-defects": { type: "boolean" },
    help: { type: "boolean", short: "h" },
  },
  allowPositionals: true,
});
if (values.help) {
  console.log(usage);
  process.exit(0);
}
const workspace = import.meta.dir;
const docs = join(workspace, "docs");
const stages = values["stage-evidence"];
const paired = values["paired-native-defects"];
if (stages && !paired && !positionals.length) {
  await auditStageEvidence(docs, values["show-missing"] ?? false);
  process.exit(0);
}
if (paired && !stages && !positionals.length) {
  const { corpora, obligation } = await readToml<{ corpora: Record<string, string>; obligation: Obligation[] }>(
    join(docs, "parity-inventory.toml"),
  );
  const defects = await verifyPairedNativeDefects(corpora, obligation);
  requireEvidence(defects.size, "Expected a paired native-defect disposition");
  console.log("Paired native defects verified from saved KINK locks");
  for (const id of defects) console.log(`  ${id}`);
  process.exit(0);
}
if (stages || paired || positionals.length !== 2) {
  console.error(usage);
  process.exit(2);
}

const corpus = join(workspace, "integration", "kink");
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
