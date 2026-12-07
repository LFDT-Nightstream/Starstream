import { dirname, join, resolve } from "node:path";
import { parse } from "smol-toml";

export type ComparisonWitness = { corpus: string; view: string; program: string; implementation: string };
export type PeerWitness = { corpus: string; check: string; program: string; subjects: string[] };
export type QueryWitness = { corpus: string; pattern: string; program: string };
type OutcomeDifference = { view: string; krs: string; native: string };
type ComparedAst = Pick<ComparisonWitness, "view" | "implementation">;
export type PairedNativeDefect = ComparisonWitness & (
  { pattern: string; comparison_witness?: never } |
  { comparison_witness: ComparedAst; pattern?: never }
) & (
  { message_contains: string; outcome_difference?: never } |
  { outcome_difference: OutcomeDifference; message_contains?: never }
);
type DefectDisposition = {
  id: string;
  status: string;
  native_defect?: unknown;
  paired_native_defect?: PairedNativeDefect;
};

type ComparisonResult = {
  program: string; view: string; implementation: string; required: boolean; verdict: string; outcome: string;
  request_sha256?: string; difference?: string;
};
type PeerResult = { check: string; program: string; verdict: string; classes: string[][]; incomplete?: string[] };
type QueryPattern = { id: string; status: string; witness?: string };
type Lock = {
  definition: string;
  compare?: { spec: { outcome: string }; verdict?: ComparisonResult[]; check?: PeerResult[] };
  query?: { spec: { outcome: string }; pattern?: QueryPattern[] };
};
type Flow = {
  spec: { krs?: { package: string; definition: string } };
  projection: { name: string; kind: string; relation?: string; compare?: string[] }[];
  implementation: { name: string; views: { projection: string; required: boolean }[] }[];
};

const repository = resolve(import.meta.dir, "../..");

export async function readToml<T>(path: string): Promise<T> {
  return parse(await Bun.file(path).text(), { integersAsBigInt: "asNeeded" }) as T;
}

export function frozenObserverSource(path: string, sha256: string) {
  const source = Bun.spawnSync(["git", "-C", repository, "show", `a34f1181765c16dbb82a1f8828bc3f9d1fcec303:${path}`]);
  if (source.exitCode !== 0) throw new Error(source.stderr.toString());
  if (Bun.CryptoHasher.hash("sha256", source.stdout, "hex") !== sha256) {
    throw new Error(`Frozen observer source differs from its record: ${path}`);
  }
  return source.stdout;
}

export async function loadWitnesses(corpora: Record<string, string>) {
  const entries = await Promise.all(Object.entries(corpora).map(async ([corpus, path]) => {
    const lock = await readToml<Lock>(join(repository, path));
    const compare = lock.compare?.spec?.outcome === "admitted" ? lock.compare : undefined;
    const comparisons = compare?.verdict ?? [];
    const agreeing = comparisons.filter((row) => row.required && row.verdict === "equal" && row.outcome !== "failed");
    const queries = lock.query?.spec?.outcome === "admitted" ? lock.query.pattern ?? [] : [];
    return [corpus, { definition: lock.definition, comparisons, agreeing, peers: compare?.check ?? [], queries }] as const;
  }));
  return new Map(entries);
}

type Witnesses = Awaited<ReturnType<typeof loadWitnesses>>;

function comparisonMatches(record: ComparisonResult, witness: ComparisonWitness): boolean {
  return record.view === witness.view && record.program === witness.program && record.implementation === witness.implementation;
}

export function hasComparisonWitness(witnesses: Witnesses, witness: ComparisonWitness, outcome?: string): boolean {
  return witnesses.get(witness.corpus)?.agreeing.some((record) =>
    comparisonMatches(record, witness) && (outcome === undefined || record.outcome === outcome)) ?? false;
}

export function hasPeerWitness(witnesses: Witnesses, witness: PeerWitness): boolean {
  const record = witnesses.get(witness.corpus)?.peers.find(({ check, program }) =>
    check === witness.check && program === witness.program);
  if (record?.verdict !== "holds" || record.incomplete?.length || record.classes.length !== 1) return false;
  const expected = new Set(witness.subjects);
  const actual = new Set(record.classes[0]);
  return expected.size >= 2 && expected.size === witness.subjects.length &&
    actual.size === record.classes[0].length && expected.symmetricDifference(actual).size === 0;
}

export function hasQueryWitness(witnesses: Witnesses, witness: QueryWitness): boolean {
  return witnesses.get(witness.corpus)?.queries.some(({ id, status, witness: program }) =>
    id === witness.pattern && status === "hit" && program === witness.program) ?? false;
}

export async function verifyPairedNativeDefects(
  corpora: Record<string, string>,
  obligations: DefectDisposition[],
  loadedWitnesses?: Witnesses,
): Promise<Set<string>> {
  const dispositions = obligations.flatMap(({ id, status, native_defect, paired_native_defect }) => {
    if (paired_native_defect === undefined) return [];
    if (status !== "native-defect" || native_defect !== undefined) {
      throw new Error(`${id} needs a separate native-defect disposition for its paired evidence`);
    }
    if (!Object.hasOwn(corpora, paired_native_defect.corpus)) {
      throw new Error(`${id} has no registered KINK lock for ${paired_native_defect.corpus}`);
    }
    return [{ id, defect: paired_native_defect }];
  });
  const ids = new Set(dispositions.map(({ id }) => id));
  if (ids.size !== dispositions.length) throw new Error("Duplicate paired native-defect disposition");
  const pairedCorpora = Object.fromEntries(dispositions.map(({ defect: { corpus } }) => [corpus, corpora[corpus]]));
  const witnesses = loadedWitnesses ?? await loadWitnesses(pairedCorpora);
  const flows = new Map(await Promise.all(Object.entries(pairedCorpora).map(async ([corpus, lock]) => {
    const directory = dirname(join(repository, lock));
    const flow = await readToml<Flow>(join(directory, "FLOW.toml"));
    return [corpus, { directory, flow }] as const;
  })));

  for (const { id, defect } of dispositions) {
    const { corpus, program, pattern, comparison_witness, view, implementation, message_contains, outcome_difference } = defect;
    const canonical = witnesses.get(corpus);
    const { directory, flow } = flows.get(corpus)!;
    const spec = flow.spec.krs;
    if (!spec || canonical?.definition !== `${spec.package}:${spec.definition}`) {
      throw new Error(`${id} needs a saved lock for the corpus's KRS definition`);
    }
    const matches = canonical.comparisons.filter((record) => comparisonMatches(record, defect));
    const comparison = matches[0];
    const expectedEnd = outcome_difference ? "final" : "rejected";
    if (matches.length !== 1 || !comparison.required || comparison.verdict !== "equal" || comparison.outcome !== expectedEnd) {
      throw new Error(`${id} lacks a required saved native snapshot result for ${corpus}:${view} / ${implementation} on ${program}`);
    }
    const projection = flow.projection.find(({ name }) => name === view);
    const oracle = flow.implementation.find(({ name }) => name === implementation);
    if (projection?.kind !== (outcome_difference ? "end" : "accepts") || projection.relation !== "snapshot" ||
        !oracle?.views.some((entry) => entry.projection === view && entry.required)) {
      throw new Error(`${id} needs a required snapshot view for ${corpus}:${view} / ${implementation}`);
    }
    const snapshot = Bun.file(join(directory, "snapshots", view, `${program}.json`));
    if (!(await snapshot.exists())) throw new Error(`${id} lacks the native snapshot on ${program}`);
    const native: { answer?: string; message?: unknown; end?: string; cells?: { outcome?: string } } = await snapshot.json();
    if (outcome_difference) {
      if (native?.end !== "final" || native.cells?.outcome !== outcome_difference.native ||
          !oracle.views.some((entry) => entry.projection === outcome_difference.view && !entry.required) ||
          !hasOutcomeDifference(canonical.comparisons, flow, defect, comparison, outcome_difference)) {
        throw new Error(`${id} lacks the saved runtime outcome difference on ${program}`);
      }
    } else if (
      native?.answer !== "rejected" || typeof native.message !== "string" ||
      typeof message_contains !== "string" || !message_contains.trim() || !native.message.includes(message_contains)
    ) {
      throw new Error(`${id} has a changed native diagnostic on ${program}`);
    }
    if (comparison_witness) {
      const witness = { corpus, program, ...comparison_witness };
      const ast = flow.projection.find(({ name }) => name === witness.view);
      const observer = flow.implementation.find(({ name }) => name === witness.implementation);
      const astMatches = canonical.comparisons.filter((record) => comparisonMatches(record, witness));
      const [result] = astMatches;
      if (pattern !== undefined || outcome_difference || witness.implementation === implementation ||
          ast?.kind !== "end" || ast.relation !== undefined || ast.compare?.length !== 1 || ast.compare[0] !== "ast" ||
          !observer?.views.some((entry) => entry.projection === witness.view && entry.required) ||
          astMatches.length !== 1 || !result.required || result.verdict !== "equal" || result.outcome !== "final" ||
          !/^[0-9a-f]{64}$/.test(comparison.request_sha256 ?? "") || result.request_sha256 !== comparison.request_sha256) {
        throw new Error(`${id} lacks a required same-input KRS AST comparison for ${corpus}:${witness.view} on ${program}`);
      }
    } else {
      const queries = canonical.queries.filter(({ id }) => id === pattern);
      if (queries.length !== 1 || queries[0].status !== "hit" || queries[0].witness !== program) {
        throw new Error(`${id} lacks an admitted KRS query hit for ${corpus}:${pattern} on ${program}`);
      }
    }
  }
  return ids;
}

function hasOutcomeDifference(
  comparisons: ComparisonResult[], flow: Flow, witness: ComparisonWitness,
  snapshot: ComparisonResult, expected: OutcomeDifference,
): boolean {
  const projection = flow.projection.find(({ name }) => name === expected.view);
  if (typeof expected.krs !== "string" || typeof expected.native !== "string" ||
      expected.krs === expected.native || !expected.krs.trim() || !expected.native.trim() ||
      projection?.kind !== "end" || projection.relation !== undefined ||
      projection.compare?.length !== 1 || projection.compare[0] !== "outcome") return false;

  const matches = comparisons.filter((record) => comparisonMatches(record, { ...witness, view: expected.view }));
  const [record] = matches;
  if (matches.length !== 1 || record.required || record.verdict !== "different" || record.outcome !== "final" ||
      !/^[0-9a-f]{64}$/.test(snapshot.request_sha256 ?? "") || record.request_sha256 !== snapshot.request_sha256 ||
      !record.difference) return false;

  type Side = { name?: string; complete?: boolean; ends?: number; value?: { document?: string; truncated?: boolean } };
  const difference: { format?: string; at?: string; cell?: string; left?: Side; right?: Side } = JSON.parse(record.difference);
  const matchesEnd = (side: Side | undefined, name: string, outcome: string) =>
    side?.name === name && side.complete === true && side.ends === 1 && side.value?.truncated === false &&
    side.value.document === outcome;
  return difference.format === "krs-difference/3" && difference.at === "cell" && difference.cell === "outcome" &&
    matchesEnd(difference.left, "definition", expected.krs) && matchesEnd(difference.right, "implementation", expected.native);
}
