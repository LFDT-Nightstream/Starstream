import { basename, dirname, relative, resolve } from "node:path";
import { isDeepStrictEqual } from "node:util";
import { type ComparisonWitness, type PeerWitness, type QueryWitness } from "./kink-evidence.ts";
import {
  checkProgramInputs, corpusReader, findProgram, missingProgram, savedEvidence,
  type CasePresence, type SavedEvidence, type SavedEvidenceIssue,
} from "./kink-program-presence.ts";
import { type ArtifactFamilyReport } from "./upstream-artifact-presence.ts";

export type MappedFamily = {
  id: string;
  native_suite: string;
  corpus?: string;
  excluded_source?: string;
  artifact_wrappers?: boolean;
  selector_count: number;
  variant_count: number;
};
export type PartialEvidence = { native_suite: string; selector: string; variant: string; observation: string; peer: PeerWitness };
export type PresenceDisposition = {
  native_source: string; native_suite?: string; test?: string; tests?: string[]; selector_prefix?: string; selector_count?: number;
  status: string; reason: string; evidence?: string; native_release_required?: true;
};
type NamedEvidence = { comparison_evidence?: ComparisonWitness[]; peer_evidence?: PeerWitness[]; query_evidence?: QueryWitness[] };
export type MappedObservation = {
  native_suite: string; native_source: string; observation: string;
  cases: (NamedEvidence & { selector: string })[];
};
type SemanticScope = { required_observations: string[]; native_only: string[] };
type NativeMapping = {
  native_source: string; native_suite?: string; native_module?: string; corpus?: string;
  cases: {
    test: string; selector?: string; case?: string; corpus?: string; input?: string; observations?: string[];
    native_baseline_status?: string;
    semantic_scope?: SemanticScope;
  }[];
};
type Variant = {
  corpus: string; program: string; observations: string[]; input?: string;
  semantic_scope?: SemanticScope;
};
type Observed = { observation: string; corpus: string; program: string; complete: boolean } & CasePresence & SavedEvidence;
type VariantReport = Variant & CasePresence & SavedEvidence & {
  mode: "krs-stage" | "native-harness" | "native-snapshot" | "parked-emitter";
  witnesses: Observed[];
};
type Row = CasePresence & SavedEvidence & {
  selector: string; source: string; program: string; corpus: string; excluded: boolean; mappedVariants: VariantReport[];
};
export type MappedFamilyReport = {
  id: string; native_suite: string; corpus: string; denominator: number; unavailable: number; rows: Row[];
  present: number; inputReady: number; savedRun: number; compared: number; agreed: number;
  excluded: number;
  mappedVariantCounts: { denominator: number; present: number; inputReady: number; compared: number; partialCompared: number; nativeOnly: number };
};

const workspace = import.meta.dir;
const repository = resolve(workspace, "../..");
const noEvidence = { savedRun: false, compared: false, agreed: false };

function fromSuite(suite: { source: string }, source: string, selector: string) {
  if (suite.source === source) return true;
  const module = relative(dirname(suite.source), source);
  if (basename(suite.source) !== "lib.rs" || module.startsWith("../") || !module.endsWith(".rs")) return false;
  return selector.startsWith(`${module.replace(/(?:\/mod)?\.rs$/, "").replaceAll("/", "::")}::`);
}

export async function auditMappedPresence(
  families: MappedFamily[], census: { id: string; source: string; passed: string[] }[],
  mappings: NativeMapping[], dispositions: PresenceDisposition[], observations: MappedObservation[], partial: PartialEvidence[],
  artifactFixtures: ArtifactFamilyReport | undefined, corpora: Record<string, string>,
  scopedMultifileFixtures: ReadonlySet<string>,
) {
  const issues: SavedEvidenceIssue[] = [];
  const readCorpus = corpusReader(corpora, issues);
  const directories = new Map(Object.entries(corpora).map(([alias, file]) =>
    [alias, relative(workspace, dirname(resolve(repository, file)))]));

  const reports = await Promise.all(families.map(async (family): Promise<MappedFamilyReport> => {
    const suite = census.find(({ id }) => id === family.native_suite);
    if (!suite) throw new Error(`Unknown native census suite ${family.native_suite}`);
    const candidates = mappings.flatMap(({ native_source, native_suite, native_module, corpus, cases }) =>
      cases.flatMap((row) => {
        const selector = row.selector ?? (native_module ? `${native_module}::${row.test}` : row.test);
        const directory = row.corpus ?? corpus;
        if (!directory || (row.native_baseline_status && row.native_baseline_status !== "passed") ||
            (native_suite && native_suite !== suite.id) || !fromSuite(suite, native_source, selector) ||
            (family.artifact_wrappers ? !row.input : directory !== family.corpus)) return [];
        return [{ selector, source: native_source, corpus: directory, program: row.case ?? selector,
          observations: row.observations ?? [], input: row.input, semantic_scope: row.semantic_scope }];
      }));
    const excluded = new Map<string, { source: string; reason: string }>();
    for (const notion of dispositions) {
      if (notion.status !== "outside-semantic-slice" || (notion.native_suite && notion.native_suite !== suite.id) ||
          (family.excluded_source ? notion.native_source !== family.excluded_source : notion.native_source !== suite.source)) continue;
      const tests = suite.passed.filter((selector) => notion.test === selector ||
        (notion.selector_prefix && selector.startsWith(notion.selector_prefix)));
      if (notion.selector_prefix && tests.length !== notion.selector_count) throw new Error(`Out-of-scope census changed for ${notion.native_source}`);
      for (const selector of tests) excluded.set(selector, { source: notion.native_source, reason: notion.reason });
    }
    const selectors = new Set([...candidates.map(({ selector }) => selector), ...excluded.keys()]);
    if (selectors.size !== family.selector_count || candidates.length !== family.variant_count ||
        ![...selectors].every((selector) => suite.passed.includes(selector))) {
      throw new Error(`Invalid scope for ${family.id} in the baseline census`);
    }

    const rows = await Promise.all([...selectors].map(async (selector): Promise<Row> => {
      const bindings = candidates.filter((row) => row.selector === selector);
      if (new Set(bindings.map(({ corpus, program }) => JSON.stringify([corpus, program]))).size !== bindings.length) {
        throw new Error(`Duplicate mapped program for ${suite.id}::${selector}`);
      }
      const outside = excluded.get(selector);
      if (outside && bindings.length) throw new Error(`Conflicting presence and exclusions for ${suite.id}::${selector}`);
      const source = bindings[0]?.source ?? outside!.source;
      const variants = await Promise.all(bindings.map(async (binding): Promise<VariantReport> => {
        const { corpus, program: programId, observations: scope, semantic_scope: qualified } = binding;
        if (family.artifact_wrappers) {
          const stage = artifactFixtures?.rows.find(({ fixture }) => fixture === binding.input)?.stages[0];
          if (!stage || stage.program !== programId || stage.corpus !== corpus || stage.mode === "independent") {
            throw new Error(`Wrong fixture join for ${suite.id}::${selector}: ${programId}`);
          }
          const scoped = suite.id === "starstream-to-wasm/snapshots" && selector === "multifile" &&
            scopedMultifileFixtures.has(binding.input ?? "");
          return { ...binding, ...stage, inputReady: scoped, savedRun: scoped, compared: scoped, agreed: scoped, witnesses: [] };
        }
        const { flow, alias, witnesses: lock } = await readCorpus(corpus);
        const mode = scope.includes("native-harness-assertions") ? "native-harness" :
          (scope.some((name) => name.endsWith("-snapshot")) ||
            (flow?.projection?.length && flow.projection.every(({ relation }) => relation === "snapshot"))) ?
            "native-snapshot" : "krs-stage";
        const requiredObservations = new Set(qualified?.required_observations ?? []);
        if (qualified && (mode !== "native-harness" || !requiredObservations.size ||
            requiredObservations.size !== qualified.required_observations.length || !qualified.native_only.length ||
            qualified.native_only.some((entry) => !entry.trim()))) {
          throw new Error(`Invalid scoped harness dispositions for ${suite.id}::${selector}`);
        }
        const absent = (reason: string, inputs?: string[]): VariantReport =>
          ({ ...binding, mode, ...missingProgram(reason, inputs), ...noEvidence, witnesses: [] });
        if (!flow) return absent("corpus manifest missing");
        const root = resolve(workspace, corpus, flow.corpus?.root ?? ".");
        const found = await findProgram(root, programId, flow, true);
        if ("unavailable" in found && found.unavailable) return absent("case document unavailable", [found.unavailable]);
        const { program, document } = found;
        if (!program) return absent("exact program declaration missing");
        if (mode === "native-harness" && (program.inputs?.test_suite !== suite.id || program.inputs.test_name !== selector)) {
          return absent("declared native harness selector differs");
        }
        const registered = await checkProgramInputs(program, root, flow, document ? [document] : [], found.root);
        const direct = mode === "krs-stage" ? savedEvidence(programId, flow, alias, lock, [],
          scope.every((name) => name === "acceptance") ? undefined : [], undefined) : noEvidence;
        const notes = observations.filter((row) => row.native_suite === suite.id && row.native_source === source)
          .flatMap(({ observation, cases }) => cases.filter((entry) => entry.selector === selector)
            .map((entry) => ({ ...entry, observation, complete: qualified ? requiredObservations.has(observation) :
              scope.length === 1 && scope[0] === observation })));
        for (const observation of requiredObservations) {
          if (!notes.some((note) => note.observation === observation &&
              ((note.peer_evidence?.length ?? 0) > 0 || (note.comparison_evidence?.length ?? 0) > 0))) {
            throw new Error(`Missing required comparison ${observation} for ${suite.id}::${selector}`);
          }
        }
        const partialNotes = partial.filter(({ native_suite, selector: test, variant }) =>
          native_suite === suite.id && test === selector && variant === programId)
          .map(({ observation, peer }) => ({ observation, peer_evidence: [peer], complete: false }));
        const related = [...notes, ...partialNotes] as (NamedEvidence & { observation: string; complete: boolean })[];
        const observed = await Promise.all(related.flatMap((entry) => {
          const refs = [...(entry.peer_evidence ?? []), ...(entry.comparison_evidence ?? []), ...(entry.query_evidence ?? [])];
          return [...new Map(refs.map(({ corpus, program }) => [JSON.stringify([corpus, program]), { corpus, program }])).values()]
            .filter(({ corpus: refCorpus, program: refProgram }) => directories.get(refCorpus) !== corpus || refProgram === programId)
            .map(async ({ corpus: refCorpus, program: refProgram }): Promise<Observed> => {
              const directory = directories.get(refCorpus);
              if (!directory) throw new Error(`Unknown saved comparison corpus ${refCorpus}`);
              const identity = { observation: entry.observation, corpus: directory, program: refProgram, complete: entry.complete };
              const witness = await readCorpus(directory);
              if (!witness.flow) return { ...identity, ...missingProgram("comparison manifest missing"), ...noEvidence };
              const witnessRoot = resolve(workspace, directory, witness.flow.corpus?.root ?? ".");
              const selected = await findProgram(witnessRoot, refProgram, witness.flow, true);
              if (!selected.program) return { ...identity, ...missingProgram("comparison program missing"), ...noEvidence };
              if ((family.id === "module-loader" || family.id === "module-checker") &&
                  (found.root !== selected.root || !isDeepStrictEqual(
                    { entry_path: "main.star", ...program.inputs }, { entry_path: "main.star", ...selected.program.inputs },
                  ))) return { ...identity, ...missingProgram("comparison fixture inputs differ"), ...noEvidence };
              const availability = await checkProgramInputs(selected.program, witnessRoot, witness.flow,
                selected.document ? [selected.document] : [], selected.root);
              const peers = entry.peer_evidence ?? [];
              const comparisons = entry.comparison_evidence ?? [];
              const queries = entry.query_evidence ?? [];
              const evidence = savedEvidence(refProgram, witness.flow, witness.alias, witness.witnesses, peers, comparisons, queries);
              if (qualified && entry.complete) {
                const applicable = (ref: ComparisonWitness | PeerWitness) => ref.corpus === refCorpus && ref.program === refProgram;
                const required = [
                  ...peers.filter(applicable).map((ref) => savedEvidence(refProgram, witness.flow, witness.alias, witness.witnesses, [ref], [], [])),
                  ...comparisons.filter(applicable).map((ref) => savedEvidence(refProgram, witness.flow, witness.alias, witness.witnesses, [], [ref], [])),
                ];
                if (required.length) {
                  for (const key of ["savedRun", "compared", "agreed"] as const) {
                    evidence[key] = required.every((receipt) => receipt[key]);
                  }
                }
              }
              return { ...identity, ...availability, ...evidence };
            });
        }));
        const full = observed.filter(({ complete }) => complete);
        const hasFullEvidence = (key: "inputReady" | keyof SavedEvidence) => qualified ?
          [...requiredObservations].every((observation) => {
            const matching = full.filter((witness) => witness.observation === observation);
            return matching.length > 0 && matching.every((witness) => witness[key]);
          }) : full.some((witness) => witness[key]);
        return {
          ...binding, ...registered, mode, witnesses: observed,
          inputReady: (mode === "krs-stage" && registered.inputReady) || hasFullEvidence("inputReady"),
          savedRun: direct.savedRun || hasFullEvidence("savedRun"),
          compared: direct.compared || hasFullEvidence("compared"),
          agreed: direct.agreed || hasFullEvidence("agreed"),
        };
      }));
      const allVariants = (key: "present" | "inputReady" | keyof SavedEvidence) =>
        variants.length > 0 && variants.every((variant) => variant[key]);
      return {
        source, selector, corpus: family.corpus ?? bindings[0]?.corpus ?? "", program: bindings[0]?.program ?? "",
        excluded: !!outside, mappedVariants: variants,
        reason: outside?.reason ?? (allVariants("inputReady") ? undefined : "complete independent inputs unavailable"),
        present: allVariants("present"), inputReady: allVariants("inputReady"), savedRun: allVariants("savedRun"),
        compared: allVariants("compared"), agreed: allVariants("agreed"),
        requiredInputs: [...new Set(variants.flatMap(({ requiredInputs, witnesses }) =>
          [...requiredInputs, ...witnesses.flatMap(({ requiredInputs }) => requiredInputs)]))],
        missingInputs: [...new Set(variants.flatMap(({ missingInputs, witnesses }) =>
          [...missingInputs, ...witnesses.flatMap(({ missingInputs }) => missingInputs)]))],
      };
    }));
    const variants = rows.flatMap(({ mappedVariants }) => mappedVariants);
    return {
      id: family.id, native_suite: suite.id, corpus: family.corpus ?? "", denominator: rows.length, rows,
      present: rows.filter(({ present }) => present).length, inputReady: rows.filter(({ inputReady }) => inputReady).length,
      unavailable: rows.filter(({ present, inputReady }) => present && !inputReady).length,
      savedRun: rows.filter(({ savedRun }) => savedRun).length, compared: rows.filter(({ compared }) => compared).length,
      agreed: rows.filter(({ agreed }) => agreed).length, excluded: rows.filter(({ excluded }) => excluded).length,
      mappedVariantCounts: {
        denominator: variants.length,
        present: variants.filter(({ present }) => present).length,
        inputReady: variants.filter(({ inputReady }) => inputReady).length,
        compared: variants.filter(({ compared }) => compared).length,
        partialCompared: variants.filter((variant) => !variant.compared &&
          variant.witnesses.some(({ compared }) => compared)).length,
        nativeOnly: variants.filter(({ present, mode, witnesses }) => present && mode !== "krs-stage" &&
          !witnesses.some(({ present }) => present)).length,
      },
    };
  }));
  return { reports, issues };
}
