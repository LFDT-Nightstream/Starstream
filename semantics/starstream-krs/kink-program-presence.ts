import { dirname, isAbsolute, join, relative, resolve } from "node:path";
import { hasPeerWitness, loadWitnesses, readToml, type ComparisonWitness, type PeerWitness, type QueryWitness } from "./kink-evidence.ts";

export type Program = {
  id?: string;
  text?: string;
  file?: string;
  cases?: string;
  exclude?: string | string[];
  inputs?: Record<string, unknown>;
  provenance?: { found_by?: string };
};
export type Flow = {
  spec: { krs?: { package: string; definition: string } };
  corpus?: { root?: string };
  program: Program[];
  projection?: { name: string; relation?: string }[];
  implementation?: { name: string; views: { projection: string; required: boolean }[] }[];
  check?: { name: string; projection: string; subjects: string[] }[];
  patterns?: { files: string }[];
};
export type CasePresence = {
  present: boolean;
  inputReady: boolean;
  reason?: string;
  requiredInputs: string[];
  missingInputs: string[];
};

export function references(value: unknown): string[] {
  if (value === null || typeof value !== "object") return [];
  if (Array.isArray(value)) return value.flatMap(references);
  return Object.entries(value).flatMap(([key, item]) =>
    (key === "$file" || key === "$data-file") && typeof item === "string" ? [item] : references(item));
}

export function missingProgram(reason: string, missingInputs: string[] = []): CasePresence {
  return { present: false, inputReady: false, reason, requiredInputs: [...missingInputs], missingInputs };
}

export async function findProgram(root: string, id: string, flow: Flow, includeCaseDocuments = false) {
  const programs = (flow.program ?? []).filter((program) => (program.id ?? program.file) === id);
  const caseEntries = includeCaseDocuments && id.endsWith(".toml") && id.split("/").every((part) =>
    !!part && !part.startsWith(".") && !part.includes("\\")) ?
    flow.program.filter(({ cases, exclude = [] }) => cases && new Bun.Glob(cases).match(id) &&
      ![exclude].flat().some((pattern) => new Bun.Glob(pattern).match(id))) : [];
  if (programs.length + caseEntries.length > 1) throw new Error(`Duplicate declaration of ${id} at ${root}`);
  if (caseEntries.length) {
    const document = resolve(root, id);
    if (!await Bun.file(document).exists()) return { unavailable: document };
    const program = await readToml<Program & { case?: unknown }>(document);
    if (program.case !== undefined) throw new Error(`Expected an unnamed case document at ${document}`);
    return { program, root: dirname(document), document };
  }
  return { program: programs[0], root };
}

export async function checkProgramInputs(program: Program, root: string, flow: Flow,
                                         extraInputs: string[] = [], inputDirectory = root): Promise<CasePresence> {
  const paths = [...new Set([...(program.file ? [program.file] : []), ...references(program.inputs)])];
  const inputs = paths.map((path) => resolve(inputDirectory, path));
  const availability = await Promise.all(inputs.map(async (absolute, index) => {
    const position = relative(root, absolute);
    return !isAbsolute(paths[index]) && position !== ".." && !position.startsWith("../") && await Bun.file(absolute).exists();
  }));
  const requiredInputs = [...inputs, ...extraInputs];
  const missingInputs = [
    ...inputs.filter((_, index) => !availability[index]),
    ...(await Promise.all(extraInputs.map(async (path) => await Bun.file(path).exists() ? [] : [path]))).flat(),
  ];
  const details = { present: true, requiredInputs, missingInputs };
  if (!flow.spec?.krs) return { ...details, inputReady: false, reason: "no KRS definition is declared" };
  if (program.text === undefined && !paths.length && !Object.keys(program.inputs ?? {}).length) {
    return { ...details, inputReady: false, reason: "no program source or input is declared" };
  }
  const comparesSemantics = flow.projection?.some(({ relation }) => relation !== "snapshot") ?? false;
  if (program.inputs?.test_suite && program.inputs.test_name && !comparesSemantics) {
    return { ...details, inputReady: false, reason: "native harness registration" };
  }
  if (missingInputs.length) return { ...details, inputReady: false, reason: "required input unavailable" };
  return { ...details, inputReady: true };
}

export type SavedEvidence = { savedRun: boolean; compared: boolean; agreed: boolean };

function comparableView(flow: Flow, view: string): boolean {
  return flow.projection?.some(({ name, relation }) => name === view && relation !== "snapshot") ?? false;
}

function sameSubjects(expected: string[], actual: string[]): boolean {
  return expected.length >= 2 && expected.length === actual.length &&
    new Set(expected).size === expected.length && new Set(actual).size === actual.length &&
    expected.every((subject) => actual.includes(subject));
}

export type Witnesses = Awaited<ReturnType<typeof loadWitnesses>>;

export type SavedEvidenceIssue = { corpus: string; reason: string };

const workspace = import.meta.dir;
const repository = resolve(workspace, "../..");

export function corpusReader(corpora: Record<string, string>, issues: SavedEvidenceIssue[], loaded?: Witnesses) {
  const aliases = new Map(Object.entries(corpora).map(([alias, path]) =>
    [relative(workspace, dirname(resolve(repository, path))), alias]));
  const cache = new Map<string, Promise<{ flow?: Flow; alias: string; witnesses: Witnesses }>>();
  return (corpus: string) => {
    const cached = cache.get(corpus);
    if (cached) return cached;
    const pending = (async () => {
      const manifest = join(workspace, corpus, "FLOW.toml");
      const flow = await Bun.file(manifest).exists() ? await readToml<Flow>(manifest) : undefined;
      const alias = aliases.get(corpus) ?? corpus;
      const path = corpora[alias] ?? relative(repository, join(workspace, corpus, "kink.lock"));
      const preloaded = loaded?.get(alias);
      let witnesses: Witnesses = preloaded ? new Map([[alias, preloaded]]) : new Map();
      if (!preloaded && await Bun.file(resolve(repository, path)).exists()) {
        try {
          witnesses = await loadWitnesses({ [alias]: path });
        } catch (error) {
          issues.push({ corpus: alias, reason: String(error) });
        }
      }
      return { flow, alias, witnesses };
    })();
    cache.set(corpus, pending);
    return pending;
  };
}

export function savedEvidence(programId: string, flow: Flow | undefined, alias: string | undefined,
                       witnesses: Witnesses, peerRefs: PeerWitness[], comparisonRefs?: ComparisonWitness[], queryRefs?: QueryWitness[]): SavedEvidence {
  const evidence = { savedRun: false, compared: false, agreed: false };
  const spec = flow?.spec.krs;
  const witness = alias && witnesses.get(alias);
  if (!flow || !spec || !witness || witness.definition !== `${spec.package}:${spec.definition}`) return evidence;
  evidence.savedRun = witness.queries.some(({ id, status, witness: program }) => status === "hit" && program === programId &&
    (!queryRefs || queryRefs.some((ref) => ref.corpus === alias && ref.program === program && ref.pattern === id)));

  for (const { program, view, implementation, required, verdict, outcome } of witness.comparisons) {
    if (program !== programId || !required || outcome === "failed" || !comparableView(flow, view) ||
        !flow.implementation?.some(({ name, views }) => name === implementation &&
          views.some(({ projection, required }) => projection === view && required))) continue;
    if (comparisonRefs && !comparisonRefs.some((ref) => ref.corpus === alias && ref.program === program &&
      ref.implementation === implementation && ref.view === view)) continue;
    evidence.savedRun ||= ["equal", "different", "incomplete", "agree-incomplete", "agree-up-to"].includes(verdict);
    evidence.compared ||= verdict === "equal" || verdict === "different";
    evidence.agreed ||= verdict === "equal";
  }

  for (const ref of peerRefs) {
    if (ref.corpus !== alias || ref.program !== programId ||
        !flow.check?.some(({ name, projection, subjects }) => name === ref.check &&
          comparableView(flow, projection) && sameSubjects(subjects, ref.subjects))) continue;
    const record = witness.peers.find(({ check, program }) => check === ref.check && program === ref.program);
    if (!record) continue;
    const participants = [...record.classes.flat(), ...(record.incomplete ?? [])];
    if (sameSubjects(ref.subjects, participants)) {
      evidence.savedRun = true;
      evidence.compared ||= !record.incomplete?.length &&
        (record.verdict === "holds" || record.verdict === "does-not-hold");
      evidence.agreed ||= hasPeerWitness(witnesses, ref);
    }
  }
  return evidence;
}
