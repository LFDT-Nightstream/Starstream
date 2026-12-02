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
  stages: StageReport[];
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
  stages: {
    name: string;
    mode: StageMode;
    present: number;
    inputReady: number;
    savedRun: number;
    compared: number;
    agreed: number;
  }[];
  rows: ArtifactRow[];
};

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

  function stageBindings(name: string, note: StageEvidence): Stage[] {
    const { comparison_evidence = [], peer_evidence = [], query_evidence = [] } = note;
    const keys = new Map([...comparison_evidence, ...peer_evidence, ...query_evidence]
      .map(({ corpus, program }) => [JSON.stringify([corpus, program]), { corpus, program }]));
    return [...keys.values()].map(({ corpus, program }) => {
      const directory = directoryForAlias.get(corpus);
      if (!directory) throw new Error(`Unknown artifact stage evidence corpus ${corpus}`);
      return { name, mode: "independent", corpus: directory, program, evidence: note };
    });
  }

  function summarize(id: ArtifactFamilyReport["id"], rows: ArtifactRow[]): ArtifactFamilyReport {
    const stageKinds = new Map(rows.flatMap(({ stages }) => stages.map(({ name, mode }) =>
      [JSON.stringify([name, mode]), { name, mode }] as const)));
    const stages = [...stageKinds.values()].map(({ name, mode }) => {
      const matching = rows.map(({ stages }) => stages.filter((stage) => stage.name === name && stage.mode === mode));
      return {
        name, mode,
        present: matching.filter((stages) => stages.some(({ present }) => present)).length,
        inputReady: matching.filter((stages) => stages.some(({ inputReady }) => inputReady)).length,
        savedRun: matching.filter((stages) => stages.some(({ savedRun }) => savedRun)).length,
        compared: matching.filter((stages) => stages.some(({ compared }) => compared)).length,
        agreed: matching.filter((stages) => stages.some(({ agreed }) => agreed)).length,
      };
    });
    return {
      id, denominator: rows.length, rows, stages,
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
    });
    for (const group of snapshots) {
      for (const note of group.cases.filter(({ fixture }) => fixture === id)) {
        if (!fixture.sections.includes(group.section) || !mapping.observations?.includes(group.baseline_observation)) {
          throw new Error(`Invalid Wasm ${group.observation} provenance for ${id}`);
        }
        stages.push(...stageBindings(group.observation, note));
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
          stages.push(...stageBindings(group.observation, note));
        }
      }
      return { fixture: id, test: name, recordedOutcome: recorded_outcome,
        stages: await Promise.all(stages.map((stage) => stageReport(stage, id, name, test.case))) };
    }));
    if (testRows.length !== (mapping.embedded?.length ?? 0)) throw new Error(`Extra embedded mappings for ${id}`);
    return { row: { fixture: id, stages: await Promise.all(stages.map((stage) => stageReport(stage, id))) }, testRows };
  }));

  return {
    families: [
      summarize("wasm-fixtures", audited.map(({ row }) => row)),
      summarize("embedded-tests", audited.flatMap(({ testRows }) => testRows)),
    ],
    issues,
  };
}
