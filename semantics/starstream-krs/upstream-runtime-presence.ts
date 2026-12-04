import { basename, dirname, join, relative, resolve } from "node:path";
import { isDeepStrictEqual } from "node:util";
import { exactInteger } from "./interpret/kink/overflow/matrix-source.ts";
import { hasComparisonWitness, loadWitnesses, readToml, type ComparisonWitness, type PeerWitness } from "./kink-evidence.ts";
import {
  checkProgramInputs, corpusReader, findProgram, missingProgram, references, savedEvidence,
  type CasePresence, type Program, type SavedEvidence, type SavedEvidenceIssue,
} from "./kink-program-presence.ts";

type NativeSuite = { id: string; source: string; passed: string[] };
type Test = { name: string; line: number; direct_assertion_lines: number[]; status: string; evidence: string[]; note: string };
type AssertionMap = { suite: { path: string; tests: Test[] }[] };
type Family = { id: string; native_suite: string; selector_count: number; variant_count: number; compatibility_corpus?: string };
type ExactComparison = Omit<ComparisonWitness, "corpus" | "program"> & { outcome?: "final" | "rejected" };
type ExactPeer = Pick<PeerWitness, "check" | "subjects">;
type Canonical = (ExactComparison | (ExactPeer & { inputs: string[] })) & {
  variant: string; corpus: string; program: string; observation?: string; export?: string;
  arguments?: unknown[]; inputs?: string[];
};
type IntegerSelector = {
  selector: string;
  check_overflows: boolean;
  entries: Record<string, string>;
  exports?: Record<string, string>;
};
type IntegerExecutionCohort = {
  native_suite: string; corpus: string; view: string; implementation: string;
  source_directory?: string;
} & (IntegerSelector | { fixture_index: string });
export type AssertionPresenceSettings = {
  map: string; archived_lock: string; family: Family[]; canonical: Canonical[];
  integer_execution?: IntegerExecutionCohort[];
};
type Mapping = {
  native_source: string;
  corpus?: string;
  cases: { test: string; case?: string; corpus?: string; observations?: string[] }[];
};
type Kind = "compatibility" | "canonical" | "native-harness" | "native-snapshot" | "parked-emitter";
type Asset = { kind: Kind; corpus: string; program: string; observation?: string } & CasePresence & SavedEvidence;
type Variant = { id: string; archivedAgreed: boolean; assets: Asset[] } & CountsRow;
type Row = {
  source: string;
  selector: string;
  corpus: string;
  program: string;
  sourceLine: number;
  assertionLines: number[];
  assertionScope: string;
  variants: Variant[];
} & CasePresence & SavedEvidence;
type Counts = {
  present: number; inputReady: number; savedRun: number; compared: number; agreed: number;
};
export type RuntimeFamilyReport = {
  id: string; native_suite: string; corpus: string; denominator: number; unavailable: number; rows: Row[];
  variantCounts: {
    denominator: number;
    current: Counts;
    canonical: Counts;
    compatibility: Counts;
    nativeOnly: number;
    archivedAgreed: number;
  };
  canonicalSelectors: Counts;
  archivedAgreedSelectors: number;
} & Counts;

const workspace = import.meta.dir;
const repository = resolve(workspace, "../..");
const noEvidence = { savedRun: false, compared: false, agreed: false };
const isKrs = ({ kind }: Asset) => kind === "canonical" || kind === "compatibility";

function counts(rows: CountsRow[]): Counts {
  return {
    present: rows.filter(({ present }) => present).length,
    inputReady: rows.filter(({ inputReady }) => inputReady).length,
    savedRun: rows.filter(({ savedRun }) => savedRun).length,
    compared: rows.filter(({ compared }) => compared).length,
    agreed: rows.filter(({ agreed }) => agreed).length,
  };
}
type CountsRow = SavedEvidence & Pick<CasePresence, "present" | "inputReady">;

function assetsCoverage(assets: CountsRow[]): CountsRow {
  return {
    present: assets.some(({ present }) => present),
    inputReady: assets.some(({ inputReady }) => inputReady),
    savedRun: assets.some(({ savedRun }) => savedRun),
    compared: assets.some(({ compared }) => compared),
    agreed: assets.some(({ agreed }) => agreed),
  };
}

function canonicalCoverage(assets: Asset[]): CountsRow {
  const required = assets.filter(({ kind }) => kind === "canonical");
  return required.length ? selectorCoverage(required) : assetsCoverage([]);
}

function runtimeCoverage(assets: Asset[]): CountsRow {
  return assetsCoverage([
    canonicalCoverage(assets),
    assetsCoverage(assets.filter(({ kind }) => kind === "compatibility")),
  ]);
}

function selectorCoverage(variants: CountsRow[]): CountsRow {
  return {
    present: variants.every(({ present }) => present),
    inputReady: variants.every(({ inputReady }) => inputReady),
    savedRun: variants.every(({ savedRun }) => savedRun),
    compared: variants.every(({ compared }) => compared),
    agreed: variants.every(({ agreed }) => agreed),
  };
}

async function sourceCallMatches(program: Program, document: string, currentSource: string, compatibility: Program) {
  const hex = (program.inputs?.SOURCE as { $hex?: string } | undefined)?.$hex;
  const actionFile = references(program.inputs?.ACTIONS)[0];
  if (!hex || !actionFile) return false;
  const fixture = await Bun.file(currentSource).text();
  const decoded = Buffer.from(hex, "hex").toString("utf8");
  let source = decoded;
  if (decoded.trimStart().startsWith("{")) {
    const entry = basename(currentSource);
    const bundle = JSON.parse(decoded) as { entry: string; files: [string, string][] };
    if (bundle.entry !== entry || bundle.files.length !== 1 || bundle.files[0][0] !== entry) return false;
    source = bundle.files[0][1];
  }
  const actions = await Bun.file(resolve(dirname(document), actionFile)).json();
  return source === fixture && isDeepStrictEqual(actions, compatibility.inputs?.actions);
}

type Call = { name: string; arguments: unknown[] };

function integerCallMatches(program: Program, compatibility: Program, entry: string, origin: string, selector: IntegerSelector) {
  const [legacy, ...legacyRest] = compatibility.inputs?.actions as { CallScript?: Call }[] ?? [];
  const [graph, ...graphRest] = program.inputs?.ACTIONS as { CallExport?: Call }[] ?? [];
  const expected = legacy?.CallScript;
  const actual = graph?.CallExport;
  if (program.provenance?.found_by !== origin || program.inputs?.ENTRY !== entry ||
      (compatibility.inputs?.check_overflows ?? true) !== selector.check_overflows ||
      (program.inputs?.CHECK_OVERFLOWS ?? true) !== selector.check_overflows || legacyRest.length || graphRest.length ||
      !expected || !actual || (selector.exports?.[expected.name] ?? expected.name) !== actual.name ||
      !Array.isArray(expected.arguments) || !Array.isArray(actual.arguments) ||
      expected.arguments.length !== actual.arguments.length) return false;
  try {
    return actual.arguments.every((argument, index) => exactInteger(argument) === exactInteger(expected.arguments[index]));
  } catch {
    return false;
  }
}

function integerExecutionKey(suite: string, selector: string, entry: string) {
  return JSON.stringify([suite, selector, entry]);
}

export async function auditRuntimePresence(
  settings: AssertionPresenceSettings, familyId: string | undefined, census: NativeSuite[],
  mappings: Mapping[], corpora: Record<string, string>,
) {
  const issues: SavedEvidenceIssue[] = [];
  const map = await readToml<AssertionMap>(join(workspace, settings.map));
  const archived = await loadWitnesses({ archive: relative(repository, join(workspace, settings.archived_lock)) })
    .then((witnesses) => witnesses.get("archive")).catch((error: unknown) => {
      issues.push({ corpus: settings.archived_lock, reason: String(error) });
      return undefined;
    });
  const readCorpus = corpusReader(corpora, issues);
  const families = settings.family.filter(({ id }) => !familyId || id === familyId);
  const scopedSources = new Set(census.filter(({ id }) => settings.family.some(({ native_suite }) => native_suite === id))
    .map(({ source }) => source));
  const scopedVariants = new Set(map.suite.filter(({ path }) => scopedSources.has(path))
    .flatMap(({ tests }) => tests.flatMap(({ evidence }) => evidence)));
  const replacements = Map.groupBy(settings.canonical, ({ variant }) => variant);
  const identities = new Set(settings.canonical.map((entry) =>
    JSON.stringify([entry.variant, entry.corpus, entry.program,
      ...("check" in entry ? [entry.check, ...entry.subjects] : [entry.view, entry.implementation])]),
  ));
  if (identities.size !== settings.canonical.length || [...replacements.keys()].some((id) => !scopedVariants.has(id))) {
    throw new Error("Canonical runtime cases must name mapped assertion variants without duplicate comparisons");
  }
  const cohorts = await Promise.all((settings.integer_execution ?? []).map(async (cohort) => {
    const selectors = "fixture_index" in cohort
      ? (await readToml<{ selector: IntegerSelector[] }>(join(workspace, cohort.corpus, cohort.fixture_index))).selector
      : [cohort];
    return selectors.map((selector) => ({ ...cohort, ...selector }));
  }));
  const integerCohorts = new Map<string, typeof cohorts[number][number] & { directory: string }>();
  for (const cohort of cohorts.flat()) {
    const suite = census.find(({ id }) => id === cohort.native_suite && settings.family.some(({ native_suite }) => native_suite === id));
    const test = map.suite.find(({ path }) => path === suite?.source)?.tests.find(({ name }) => name === cohort.selector);
    const entries = new Set(test?.evidence.map((id) => basename(id.split("#", 1)[0])));
    for (const [entry, directory] of Object.entries(cohort.entries)) {
      const key = integerExecutionKey(cohort.native_suite, cohort.selector, entry);
      if (!entries.has(entry) || integerCohorts.has(key)) {
        throw new Error(`Invalid integer execution entry ${entry} for ${cohort.native_suite}::${cohort.selector}`);
      }
      integerCohorts.set(key, { ...cohort, directory });
    }
  }

  async function asset(
    kind: Kind, corpus: string, id: string,
    provenance: (program: Program, root: string) => boolean,
    comparison?: ExactComparison | ExactPeer,
    extraInputs: string[] = [],
    validateGenerated?: (program: Program, document: string) => Promise<boolean>,
    observation?: string,
  ) {
    const identity = { kind, corpus, program: id, observation };
    const absent = (reason: string, files: string[] = []) =>
      ({ report: { ...identity, ...missingProgram(reason, files), ...noEvidence } as Asset });
    const { flow, alias, witnesses } = await readCorpus(corpus);
    if (!flow) return absent("corpus manifest missing");
    const root = resolve(workspace, corpus, flow.corpus?.root ?? ".");
    const found = await findProgram(root, id, flow, kind === "canonical");
    if ("unavailable" in found && found.unavailable) {
      const unavailable = absent("generated case document unavailable", [found.unavailable]);
      const missingExtras = (await Promise.all(extraInputs.map(async (path) => await Bun.file(path).exists() ? [] : [path]))).flat();
      unavailable.report.requiredInputs.push(...extraInputs);
      unavailable.report.missingInputs.push(...missingExtras);
      return unavailable;
    }
    const { program, document } = found;
    if (!program) return absent("exact program declaration missing");
    if (!provenance(program, found.root)) return absent("program provenance does not match the native selector");
    const registration = await checkProgramInputs(program, root, flow, document ? [document, ...extraInputs] : extraInputs, found.root);
    if (registration.inputReady && validateGenerated && (!document || !await validateGenerated(program, document))) {
      return absent("generated source or invocation differs from the mapped assertion");
    }
    const ref = comparison && alias ? { ...comparison, corpus: alias, program: id } : undefined;
    const evidence = !ref ? noEvidence : "check" in ref
      ? savedEvidence(id, flow, alias, witnesses, [ref], [], [])
      : savedEvidence(id, flow, alias, witnesses, [], [ref], []);
    if (ref && "outcome" in ref && ref.outcome) evidence.agreed &&= hasComparisonWitness(witnesses, ref, ref.outcome);
    return { report: { ...identity, ...registration, ...evidence }, program, root: found.root };
  }

  const reports = await Promise.all(families.map(async (family): Promise<RuntimeFamilyReport> => {
    const suite = census.find(({ id }) => id === family.native_suite);
    const tests = map.suite.find(({ path }) => path === suite?.source)?.tests;
    const cases = new Set(tests?.flatMap(({ evidence }) => evidence));
    const selectors = new Set(tests?.map(({ name }) => name));
    if (!suite || !tests || tests.length !== family.selector_count || selectors.size !== tests.length ||
        suite.passed.length !== tests.length || !suite.passed.every((selector) => selectors.has(selector)) ||
        cases.size !== family.variant_count || tests.some(({ status, evidence }) => status !== "complete" || !evidence.length) ||
        tests.reduce((sum, { evidence }) => sum + evidence.length, 0) !== cases.size) {
      throw new Error(`Invalid exact assertion map for ${family.native_suite}`);
    }
    const corpus = family.compatibility_corpus ?? "interpret/kink/native-upstream";
    const rows = await Promise.all(tests.map(async (test): Promise<Row> => {
      const sourceMappings = mappings.filter(({ native_source }) => native_source === suite.source);
      const variants = await Promise.all(test.evidence.map(async (id): Promise<Variant> => {
        const assets: Asset[] = [];
        let compatibility: Program | undefined;
        let sourceFile: string | undefined;
        if (family.compatibility_corpus) {
          const declared = await asset("compatibility", corpus, id,
            ({ file, inputs }) => !!file?.endsWith(".star") && Array.isArray(inputs?.actions),
            { view: "execution", implementation: "starstream-wasm" });
          assets.push(declared.report);
          compatibility = declared.program;
          if (declared.root && compatibility?.file) sourceFile = resolve(declared.root, compatibility.file);
        }
        const assigned = replacements.get(id) ?? [];
        for (const current of assigned) {
          if (current.observation && !sourceMappings.some(({ cases, corpus }) => cases.some((row) =>
            row.test === test.name && row.case === current.program && (row.corpus ?? corpus) === current.corpus &&
            row.observations?.includes(current.observation!)))) {
            throw new Error(`Missing exact migration observation ${current.observation} for ${suite.id}::${test.name}`);
          }
          const candidate = await asset("canonical", current.corpus, current.program, (program, root) => {
            if ("check" in current) {
              const inputs = program.inputs;
              if (inputs?.test_suite !== suite.id || inputs?.test_name !== test.name) return false;
              const source = [...references(inputs.source), ...references(inputs.fixture_sources)];
              return (current.inputs?.length ?? 0) > 0 && isDeepStrictEqual(
                source.map(file => resolve(root, file)).sort(),
                current.inputs.map(file => resolve(repository, file)).sort(),
              );
            }
            if (!current.export) return true;
            const [action, ...rest] = program.inputs?.ACTIONS as { CallExport?: { name: string; arguments: unknown[] } }[] ?? [];
            return program.provenance?.found_by === `${suite.source}::${test.name}` && action?.CallExport?.name === current.export &&
              isDeepStrictEqual(action.CallExport.arguments, current.arguments ?? []) && !rest.length;
          }, current, current.inputs?.map((file) => join(repository, file)) ?? (sourceFile ? [sourceFile] : []),
          "check" in current || current.export ? undefined : (program, document) => !!sourceFile && !!compatibility ?
            sourceCallMatches(program, document, sourceFile, compatibility) : Promise.resolve(false), current.observation);
          assets.push(candidate.report);
        }
        const [archivedSource, variantId] = id.split("#");
        const entry = basename(archivedSource);
        const graph = integerCohorts.get(integerExecutionKey(suite.id, test.name, entry));
        if (graph) {
          const program = `${graph.directory}/${variantId ?? "call"}.toml`;
          const original = compatibility;
          const originalSource = graph.source_directory ? join(workspace, graph.corpus, graph.source_directory, entry) : sourceFile;
          const candidate = await asset("canonical", graph.corpus, program, (input) =>
            !!original && !!sourceFile && basename(sourceFile) === entry &&
            integerCallMatches(input, original, entry, `${suite.source}::${test.name}`, graph),
          { view: graph.view, implementation: graph.implementation, outcome: "final" },
          originalSource ? [originalSource] : [], undefined, "integer-execution-outcome");
          assets.push(candidate.report);
        }
        for (const mapping of sourceMappings) {
          for (const row of mapping.cases.filter(({ test: native, case: program }) => native === test.name && program)) {
            const directory = row.corpus ?? mapping.corpus;
            if (!directory || assigned.some(({ corpus, program }) => corpus === directory && program === row.case)) continue;
            const nativeHarness = row.observations?.includes("native-harness-assertions");
            const kind = nativeHarness ? "native-harness" : directory.startsWith("emit-wasm/") ? "parked-emitter" : "native-snapshot";
            assets.push((await asset(kind, directory, row.case!, (program, root) =>
              nativeHarness ? program.inputs?.test_suite === suite.id && program.inputs.test_name === test.name :
                references(program.inputs?.source).some((file) =>
                  relative(join(repository, id.split("#")[0]), resolve(root, file)).split("/")[0] !== ".."),
            )).report);
          }
        }
        const archivedAgreed = archived?.definition === "starstream-krs:main" && archived.agreeing.some((row) =>
          row.program === id && row.view === "execution" && row.implementation === "starstream-wasm");
        return { id, archivedAgreed: !!archivedAgreed, assets, ...runtimeCoverage(assets) };
      }));
      const all = variants.flatMap(({ assets }) => assets);
      const current = selectorCoverage(variants);
      const present = variants.every(({ assets }) => assets.some(({ present }) => present));
      return {
        selector: test.name, source: suite.source, corpus, program: test.evidence[0], sourceLine: test.line,
        assertionLines: test.direct_assertion_lines, assertionScope: test.note, variants,
        ...current, present, reason: present && !current.inputReady ? "complete independent inputs unavailable" : undefined,
        requiredInputs: [...new Set(all.flatMap(({ requiredInputs }) => requiredInputs))],
        missingInputs: [...new Set(all.flatMap(({ missingInputs }) => missingInputs))],
      };
    }));
    const variants = rows.flatMap(({ variants }) => variants);
    const canonicalFor = (variant: Variant) => canonicalCoverage(variant.assets);
    return {
      id: family.id, native_suite: suite.id, corpus, denominator: rows.length, rows, ...counts(rows),
      unavailable: rows.filter(({ present, inputReady }) => present && !inputReady).length,
      canonicalSelectors: counts(rows.map(({ variants }) => selectorCoverage(variants.map(canonicalFor)))),
      archivedAgreedSelectors: rows.filter(({ variants }) => variants.every(({ archivedAgreed }) => archivedAgreed)).length,
      variantCounts: {
        denominator: variants.length,
        current: counts(variants),
        canonical: counts(variants.map(canonicalFor)),
        compatibility: counts(variants.map(({ assets }) => assetsCoverage(assets.filter(({ kind }) => kind === "compatibility")))),
        nativeOnly: variants.filter(({ assets }) => assets.some((row) => row.present && !isKrs(row)) &&
          !assets.some((row) => row.present && isKrs(row))).length,
        archivedAgreed: variants.filter(({ archivedAgreed }) => archivedAgreed).length,
      },
    };
  }));
  return { reports, issues };
}
