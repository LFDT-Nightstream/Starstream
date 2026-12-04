import { dirname, join, relative, resolve } from "node:path";
import {
  type ComparisonWitness, type PeerWitness, type QueryWitness,
} from "./kink-evidence.ts";
import {
  checkProgramInputs, corpusReader, findProgram, missingProgram, references, savedEvidence,
  type CasePresence, type Program, type SavedEvidence, type SavedEvidenceIssue,
} from "./kink-program-presence.ts";

export type ArtifactSettings = { native_source: string; source_acceptance_corpus: string };
export type ArtifactFixture = {
  id: string;
  snapshot: string;
  snapshot_status: string;
  sections: string[];
  embedded: { name: string; recorded_outcome: string }[];
};
export type SnapshotMapping = {
  input?: string;
  snapshot?: string;
  case?: string;
  corpus?: string;
  observations?: string[];
  ast_corpus?: string;
  type_corpus?: string;
  graph_corpus?: string;
  embedded?: { name: string; expected: string; corpus: string; case: string; observations: string[] }[];
};
type StageEvidence = {
  comparison_evidence?: ComparisonWitness[];
  peer_evidence?: PeerWitness[];
  query_evidence?: QueryWitness[];
};
export type SnapshotObservations = {
  section: string;
  observation: string;
  baseline_observation: string;
  cases: (StageEvidence & { fixture: string })[];
}[];
export type EmbeddedObservations = {
  observation: string;
  baseline_observation: string;
  recorded_outcome: string;
  cases: (StageEvidence & { fixture: string; test: string })[];
}[];

type StageMode = "independent" | "native-snapshot" | "parked-emitter";
type Stage = {
  name: string;
  mode: StageMode;
  corpus: string;
  program: string;
  baselineObservation?: string;
  evidence?: StageEvidence;
};
type StageReport = Omit<Stage, "evidence"> & CasePresence & SavedEvidence & {
  runnable: boolean;
  nativeSnapshotSaved: boolean;
};
type ArtifactRow = {
  fixture: string;
  test?: string;
  recordedOutcome?: string;
  nativeObservations: string[];
  stages: StageReport[];
};
type EvidenceCounts = {
  present: number;
  inputReady: number;
  savedRun: number;
  compared: number;
  agreed: number;
};
export type ArtifactFamilyReport = {
  id: "wasm-fixtures" | "embedded-tests";
  denominator: number;
  present: number;
  inputReady: number;
  runnable: number;
  savedRun: number;
  compared: number;
  agreed: number;
  snapshotOrParkedOnly: number;
  nativeSnapshotSaved: number;
  parkedEmitter: number;
  stages: (EvidenceCounts & { name: string; mode: StageMode })[];
  nativeObservations: (EvidenceCounts & { name: string; denominator: number })[];
  rows: ArtifactRow[];
};

const singleFileComponentObservations = [
  { label: "coordinator export", stages: [
    "completion-target-single-file-coordinator-exports",
    "completion-target-single-file-structured-coordinator-exports",
  ] },
  { label: "dynamic UTXO and effect import", stages: ["completion-target-original-dynamic-and-effect-imports"] },
  { label: "named aggregate type", stages: ["completion-target-original-named-aggregate-types"] },
  { label: "explicit host import", stages: ["completion-target-original-explicit-host-imports"] },
  { label: "effect handler export", stages: ["completion-target-original-effect-handler-exports"] },
  { label: "local resource membership", stages: ["completion-target-original-local-resource-membership"] },
  { label: "event import membership", stages: ["completion-target-original-event-import-membership"] },
  { label: "standard interface conformance", stages: ["completion-target-original-single-file-standard-interface-conformance"] },
  { label: "standard interface applicability", stages: ["completion-target-original-single-file-standard-interface-applicability"] },
  { label: "resource adapter signature", stages: ["completion-target-original-single-file-resource-adapter-signatures"] },
  { label: "resource adapter applicability", stages: ["completion-target-original-single-file-resource-adapter-applicability"] },
];

export function auditSingleFileComponentObservations(families: ArtifactFamilyReport[]) {
  const rows = (families.find(({ id }) => id === "wasm-fixtures")?.rows ?? []).filter(({ fixture, nativeObservations }) =>
    fixture.startsWith("starstream-to-wasm/tests/inputs/") && nativeObservations.includes("native-component-wit"));
  return singleFileComponentObservations.map(({ label, stages }) => {
    const missing = rows.filter((row) => {
      const matches = row.stages.filter(({ name }) => stages.includes(name));
      return matches.length !== 1 || !matches[0].inputReady || !matches[0].agreed;
    }).map(({ fixture }) => fixture);
    return { label, total: rows.length, agreed: rows.length - missing.length, missing };
  });
}

const workspaceComponentObservations = [
  { label: "test export", stage: "completion-target-original-workspace-test-exports" },
  { label: "event and coordinator import", stage: "completion-target-original-workspace-event-and-coordinator-imports" },
  { label: "resource and named-type membership", stage: "completion-target-original-workspace-resource-and-named-type-membership" },
  { label: "host and effect ABI membership", stage: "completion-target-original-workspace-host-and-abi-membership" },
  { label: "standard interface conformance", stage: "completion-target-original-workspace-standard-interface-conformance" },
  { label: "standard interface applicability", stage: "completion-target-original-workspace-standard-interface-applicability" },
  { label: "resource adapter signature", stage: "completion-target-original-workspace-resource-adapter-signatures" },
  { label: "resource adapter applicability", stage: "completion-target-original-workspace-resource-adapter-applicability" },
];

export function auditWorkspaceComponentObservations(families: ArtifactFamilyReport[]) {
  const rows = families.find(({ id }) => id === "wasm-fixtures")?.rows ?? [];
  const entries = rows.flatMap(({ stages }) => stages.filter(({ name }) => name === "original-selected-coordinator-exports")
    .map(({ program }) => ({ program, stages })));
  return workspaceComponentObservations.map(({ label, stage }) => {
    const missing = entries.filter(({ program, stages }) => {
      const matches = stages.filter((observation) => observation.name === stage && observation.program === program);
      return matches.length !== 1 || !matches[0].inputReady || !matches[0].agreed;
    }).map(({ program }) => program);
    return { label, total: entries.length, agreed: entries.length - missing.length, missing };
  });
}

export function auditMultifileWrapperScope(families: ArtifactFamilyReport[]) {
  const prefix = "starstream-to-wasm/tests/multifile/";
  const fixtures = families.find(({ id }) => id === "wasm-fixtures")?.rows.filter(({ fixture }) =>
    fixture.startsWith(prefix)) ?? [];
  const embedded = families.find(({ id }) => id === "embedded-tests")?.rows.filter(({ fixture }) =>
    fixture.startsWith(prefix)) ?? [];
  const agreed = ({ stages }: ArtifactRow, name: string, program?: string) =>
    stages.some((stage) => stage.name === name && (program === undefined || stage.program === program) &&
      stage.inputReady && stage.agreed);
  const checked = "checked-workspace-declarations-signatures-and-warning-presence";
  const rejected = "ordered-workspace-checker-diagnostics-and-warning-presence";
  const fixtureAssertions = {
    cross_contract: [checked, "original-workspace-checked-bodies"],
    cross_file_argument_label: [rejected, "argument-and-parameter-label-ranges"],
    entry_imports_helper: [checked, "original-workspace-checked-bodies"],
    helper_codegen_error: [checked, "original-workspace-checked-bodies", "script-abi-budget-diagnostic-and-primary-label"],
    helper_script_exported: [checked, "original-workspace-checked-bodies"],
    helper_type_error: [rejected, "unsigned-negation-primary-label-range"],
    importer_relative: [checked, "original-workspace-checked-bodies"],
    public_utxo: [checked, "original-workspace-checked-bodies", "original-public-utxo-resource-methods",
      "completion-target-public-utxo-constructor-and-storage"],
  };
  const componentEntries = {
    cross_contract: ["multifile/cross_contract/main", "multifile/cross_contract/other"],
    entry_imports_helper: ["multifile/entry_imports_helper"],
    helper_script_exported: ["multifile/helper_script_exported"],
    importer_relative: ["multifile/importer_relative"],
    public_utxo: ["multifile/public_utxo"],
  };
  const qualified = fixtures.filter((row) => {
    const name = row.fixture.slice(prefix.length) as keyof typeof fixtureAssertions;
    const assertions = fixtureAssertions[name];
    const entries = componentEntries[name as keyof typeof componentEntries] ?? [];
    return assertions && row.stages[0].present &&
      ["source-workspace-graph", "source-workspace-import-origins", ...assertions].every((stage) => agreed(row, stage)) &&
      entries.every((program) => agreed(row, "original-selected-coordinator-exports", program) &&
        workspaceComponentObservations.every(({ stage }) => agreed(row, stage, program)));
  }).map(({ fixture }) => fixture);
  const crossContract = embedded.find(({ fixture, test }) => fixture === `${prefix}cross_contract` && test === "test1");
  const publicUtxo = embedded.find(({ fixture, test }) =>
    fixture === `${prefix}public_utxo` && test === "Call a public method on an imported UTXO");
  const guestsAgreed = embedded.length === 2 && crossContract && publicUtxo &&
    agreed(crossContract, "embedded-return") && agreed(crossContract, "cross-contract-embedded-empty-events-and-outputs") &&
    ["embedded-return", "ordered-embedded-event-values", "embedded-utxo-output-context"]
      .every((stage) => agreed(publicUtxo, stage));
  return fixtures.length === Object.keys(fixtureAssertions).length && guestsAgreed ? new Set(qualified) : new Set<string>();
}

export function auditWrittenTypeOrigins(families: ArtifactFamilyReport[]) {
  const rows = (families.find(({ id }) => id === "wasm-fixtures")?.rows ?? []).filter(({ fixture, nativeObservations }) =>
    fixture.startsWith("starstream-to-wasm/tests/inputs/") && nativeObservations.includes("native-ast-snapshot"));
  const missing = rows.filter(({ stages }) => {
    const matches = stages.filter(({ name }) => name === "completion-target-original-written-type-origins");
    return matches.length !== 1 || !matches[0].inputReady || !matches[0].agreed;
  }).map(({ fixture }) => fixture);
  return { total: rows.length, agreed: rows.length - missing.length, missing };
}

export function auditDeclaredUtxoStorage(families: ArtifactFamilyReport[]) {
  const total = 12;
  const rows = families.find(({ id }) => id === "wasm-fixtures")?.rows ?? [];
  const matching = rows.filter(({ stages }) => stages.some(({ name }) =>
    name === "completion-target-original-utxo-declared-storage"));
  const agreed = matching.filter(({ stages }) => stages.some(({ name, agreed, inputReady }) =>
    name === "completion-target-original-utxo-declared-storage" && agreed && inputReady)).length;
  return { total, agreed, registered: matching.length };
}

export function auditEmbeddedOutputContexts(families: ArtifactFamilyReport[]) {
  const rows = (families.find(({ id }) => id === "embedded-tests")?.rows ?? [])
    .filter(({ recordedOutcome }) => recordedOutcome === "returned");
  const contextStages = new Set([
    "embedded-utxo-output-context",
    "cross-contract-embedded-empty-events-and-outputs",
    "completion-target-embedded-utxo-output-context",
  ]);
  const missing = rows.filter(({ stages }) => !stages.some(({ name, inputReady, agreed }) =>
    contextStages.has(name) && inputReady && agreed)).map(({ fixture, test }) => `${fixture}#${test}`);
  const completionTarget = rows.filter(({ stages }) => stages.some(({ name, inputReady, agreed }) =>
    name === "completion-target-embedded-utxo-output-context" && inputReady && agreed)).length;
  return { total: rows.length, agreed: rows.length - missing.length, completionTarget, missing };
}

const workspace = import.meta.dir;
const repository = resolve(workspace, "../..");
const sha256lib = "target/wasm32-unknown-unknown/release/sha256lib.wasm";
const noEvidence = { savedRun: false, compared: false, agreed: false };

function nativeInputsMatch(program: Program, root: string, source: string, test: string | undefined) {
  if (test !== undefined && program.inputs?.test_name !== test) return false;
  const path = program.file ?? references(program.inputs?.source)[0];
  if (!path) return false;
  const entry = resolve(root, path);
  const fixture = join(repository, source);
  if (source.endsWith(".star")) return entry === fixture;
  const member = relative(fixture, entry);
  if (!member || member === ".." || member.startsWith("../") || member !== program.inputs?.entry_path) return false;
  const companions = program.inputs?.fixture_paths;
  const files = references(program.inputs?.fixture_sources);
  return Array.isArray(companions) && companions.length === files.length &&
    companions.every((file, index) => {
      const path = resolve(root, files[index]);
      const dependency = relative(fixture, path);
      return dependency && dependency !== ".." && !dependency.startsWith("../") && dependency === file;
    });
}

export async function auditArtifactPresence(
  settings: ArtifactSettings, fixtures: ArtifactFixture[], mappings: SnapshotMapping[],
  snapshots: SnapshotObservations, embedded: EmbeddedObservations, corpora: Record<string, string>,
) {
  const joined = new Map(mappings.filter(({ input }) => input !== undefined).map((row) => [row.input!, row]));
  if (joined.size !== fixtures.length || joined.size !== mappings.length) {
    throw new Error("Wasm fixture census and migration mappings do not have a one-to-one join");
  }
  const directoryForAlias = new Map(Object.entries(corpora).map(([alias, path]) =>
    [alias, relative(workspace, dirname(resolve(repository, path)))]));
  const issues: SavedEvidenceIssue[] = [];
  const readCorpus = corpusReader(corpora, issues);

  async function stageReport(stage: Stage, fixture: string, test?: string, originalProgram?: string): Promise<StageReport> {
    const { evidence, ...identity } = stage;
    const { flow, alias, witnesses } = await readCorpus(stage.corpus);
    const absent = (reason: string, inputs?: string[]) =>
      ({ ...identity, ...missingProgram(reason, inputs), ...noEvidence, runnable: false, nativeSnapshotSaved: false });
    if (!flow) return absent("corpus manifest missing");

    const root = resolve(workspace, stage.corpus, flow.corpus?.root ?? ".");
    const found = await findProgram(root, stage.program, flow, evidence !== undefined);
    if ("unavailable" in found && found.unavailable) return absent("generated case document unavailable", [found.unavailable]);
    const { program, document } = found;
    if (!program) return absent("exact program declaration missing");
    const linked = document ?
      [fixture, originalProgram].some((origin) => origin && program.provenance?.found_by === origin) :
      nativeInputsMatch(program, found.root, fixture, test);
    if (!linked) return absent("program input does not match the exact native fixture selector");

    const extras = [
      ...(document ? [document] : []),
      ...(program.inputs?.needs_sha256lib === true ?
        [Bun.env.STARSTREAM_UPSTREAM_SHA256LIB ? resolve(Bun.env.STARSTREAM_UPSTREAM_SHA256LIB) : join(repository, sha256lib)] : []),
    ];
    const availability = await checkProgramInputs(program, root, flow, extras, found.root);
    const spec = flow.spec?.krs;
    const saved = witnesses.get(alias);
    const nativeSnapshotSaved = !!spec && saved?.definition === `${spec.package}:${spec.definition}` &&
      saved.comparisons.some((row) => row.program === stage.program && row.outcome === "final" &&
        flow.projection?.some(({ name, relation }) => name === row.view && relation === "snapshot") &&
        flow.implementation?.some(({ name, views }) => name === row.implementation &&
          views.some(({ projection }) => projection === row.view)));
    const runnable = stage.mode === "independent" && availability.inputReady &&
      (flow.projection?.some(({ relation }) => relation !== "snapshot") ?? false);
    const result = stage.mode === "independent" ?
      savedEvidence(stage.program, flow, alias, witnesses, evidence?.peer_evidence ?? [],
        evidence && (evidence.comparison_evidence ?? []), evidence && (evidence.query_evidence ?? [])) : noEvidence;
    return { ...identity, ...availability, ...result, runnable, nativeSnapshotSaved };
  }

  function stageBindings(
    { observation, baseline_observation }: SnapshotObservations[number] | EmbeddedObservations[number],
    note: StageEvidence,
  ): Stage[] {
    const { comparison_evidence = [], peer_evidence = [], query_evidence = [] } = note;
    const keys = new Map([...comparison_evidence, ...peer_evidence, ...query_evidence]
      .map(({ corpus, program }) => [JSON.stringify([corpus, program]), { corpus, program }]));
    return [...keys.values()].map(({ corpus, program }) => {
      const directory = directoryForAlias.get(corpus);
      if (!directory) throw new Error(`Unknown artifact stage evidence corpus ${corpus}`);
      return {
        name: observation, mode: "independent", corpus: directory, program,
        baselineObservation: baseline_observation, evidence: note,
      };
    });
  }

  function evidenceCounts(matching: StageReport[][]): EvidenceCounts {
    return {
      present: matching.filter((stages) => stages.some(({ present }) => present)).length,
      inputReady: matching.filter((stages) => stages.some(({ inputReady }) => inputReady)).length,
      savedRun: matching.filter((stages) => stages.some(({ savedRun }) => savedRun)).length,
      compared: matching.filter((stages) => stages.some(({ compared }) => compared)).length,
      agreed: matching.filter((stages) => stages.some(({ agreed }) => agreed)).length,
    };
  }

  function summarize(id: ArtifactFamilyReport["id"], rows: ArtifactRow[]): ArtifactFamilyReport {
    const stageKinds = new Map(rows.flatMap(({ stages }) => stages.map(({ name, mode }) =>
      [JSON.stringify([name, mode]), { name, mode }] as const)));
    const stages = [...stageKinds.values()].map(({ name, mode }) => {
      const matching = rows.map(({ stages }) => stages.filter((stage) => stage.name === name && stage.mode === mode));
      return { name, mode, ...evidenceCounts(matching) };
    });
    const observationNames = [...new Set(rows.flatMap(({ nativeObservations }) => nativeObservations))].sort();
    const nativeObservations = observationNames.map((name) => {
      const matching = rows.filter((row) => row.nativeObservations.includes(name))
        .map(({ stages }) => stages.filter(({ baselineObservation }) => baselineObservation === name));
      return { name, denominator: matching.length, ...evidenceCounts(matching) };
    });
    return {
      id, denominator: rows.length, rows, stages, nativeObservations,
      present: rows.filter(({ stages }) => stages[0].present).length,
      inputReady: rows.filter(({ stages }) => stages[0].inputReady).length,
      runnable: rows.filter(({ stages }) => stages.some(({ runnable }) => runnable)).length,
      savedRun: rows.filter(({ stages }) => stages.some(({ savedRun }) => savedRun)).length,
      compared: rows.filter(({ stages }) => stages.some(({ compared }) => compared)).length,
      agreed: rows.filter(({ stages }) => stages.some(({ agreed }) => agreed)).length,
      snapshotOrParkedOnly: rows.filter(({ stages }) =>
        stages.some(({ mode, present }) => mode !== "independent" && present) &&
        !stages.some(({ mode, present }) => mode === "independent" && present)).length,
      nativeSnapshotSaved: rows.filter(({ stages }) => stages.some(({ nativeSnapshotSaved }) => nativeSnapshotSaved)).length,
      parkedEmitter: rows.filter(({ stages }) => stages.some(({ mode, present }) => mode === "parked-emitter" && present)).length,
    };
  }

  const audited = await Promise.all(fixtures.map(async (fixture) => {
    const { id } = fixture;
    const mapping = joined.get(id);
    if (!mapping?.case || !mapping.corpus || mapping.snapshot !== fixture.snapshot || fixture.snapshot_status !== "matched") {
      throw new Error(`Invalid pinned Wasm fixture provenance for ${id}`);
    }
    const mode = mapping.corpus.startsWith("emit-wasm/") ? "parked-emitter" : "native-snapshot";
    const stages: Stage[] = [{ name: "baseline-fixture", corpus: mapping.corpus, mode, program: mapping.case }];
    for (const [name, corpus] of [["native-ast", mapping.ast_corpus], ["native-typecheck", mapping.type_corpus],
                                  ["native-workspace-graph", mapping.graph_corpus]]) {
      if (corpus) stages.push({ name, corpus, mode: "native-snapshot", program: mapping.case });
    }
    if (mapping.ast_corpus) stages.push({
      name: "source-acceptance", corpus: settings.source_acceptance_corpus, mode: "independent", program: mapping.case,
      baselineObservation: mapping.observations?.includes("native-ast-snapshot") ? "native-ast-snapshot" : undefined,
    });
    for (const group of snapshots) {
      for (const note of group.cases.filter(({ fixture }) => fixture === id)) {
        if (!fixture.sections.includes(group.section) || !mapping.observations?.includes(group.baseline_observation)) {
          throw new Error(`Invalid Wasm ${group.observation} provenance for ${id}`);
        }
        stages.push(...stageBindings(group, note));
      }
    }
    const testRows = await Promise.all(fixture.embedded.map(async ({ name, recorded_outcome }): Promise<ArtifactRow> => {
      const cases = mapping.embedded?.filter((test) => test.name === name) ?? [];
      if (cases.length !== 1 || cases[0].expected !== recorded_outcome) {
        throw new Error(`Invalid pinned embedded test provenance for ${id}#${name}`);
      }
      const test = cases[0];
      const stages: Stage[] = [{ name: "native-embedded-test", corpus: test.corpus, program: test.case, mode: "native-snapshot" }];
      for (const group of embedded) {
        for (const note of group.cases.filter(({ fixture, test }) => fixture === id && test === name)) {
          if (group.recorded_outcome !== recorded_outcome || !test.observations.includes(group.baseline_observation)) {
            throw new Error(`Invalid embedded ${group.observation} provenance for ${id}#${name}`);
          }
          stages.push(...stageBindings(group, note));
        }
      }
      return { fixture: id, test: name, recordedOutcome: recorded_outcome, nativeObservations: test.observations,
        stages: await Promise.all(stages.map((stage) => stageReport(stage, id, name, test.case))) };
    }));
    if (testRows.length !== (mapping.embedded?.length ?? 0)) throw new Error(`Extra embedded mappings for ${id}`);
    return {
      row: { fixture: id, nativeObservations: mapping.observations ?? [],
        stages: await Promise.all(stages.map((stage) => stageReport(stage, id))) },
      testRows,
    };
  }));

  return {
    families: [
      summarize("wasm-fixtures", audited.map(({ row }) => row)),
      summarize("embedded-tests", audited.flatMap(({ testRows }) => testRows)),
    ],
    issues,
  };
}
