import { basename, dirname, isAbsolute, join, relative, resolve } from "node:path";
import { readToml, type ComparisonWitness, type PeerWitness, type QueryWitness } from "./kink-evidence.ts";
import {
  checkProgramInputs, corpusReader, findProgram, missingProgram, savedEvidence,
  type CasePresence, type Flow, type SavedEvidence, type SavedEvidenceIssue, type Witnesses,
} from "./kink-program-presence.ts";
import { type MappedObservation } from "./upstream-mapped-presence.ts";

type Disposition = "pending" | "native-quint-only" | "verified";
type InputCase = { corpus: string; program: string; flow_sha256: string; sha256: Record<string, string> };
type Delta = {
  native_source: string;
  tests: string[];
  owner: string;
  obligations: string[];
  observation: string;
  evidence: Disposition;
  native_evidence?: string;
  native_release_required?: true;
  input_cases?: Record<string, InputCase[]>;
  locked_cases?: Record<string, string[]>;
  locked_peers?: Record<string, PeerWitness[]>;
  locked_queries?: Record<string, QueryWitness[]>;
};
export type TargetMigration = { baseline: string; target: string; target_delta: Delta[] };
export type ReferenceTarget = { starstream: string; previous_native_census: string };
type BoundaryBaseline = { source: string; passed: string[]; intended_rejection: string[] };
type BoundaryMapping = {
  native_source: string; native_suite?: string; corpus?: string;
  cases: { test: string; case?: string; corpus?: string; observations?: string[] }[];
};
type Reference = { corpus: string; program: string } & (
  ({ kind: "input" } & InputCase) |
  { kind: "compare"; comparison?: ComparisonWitness } |
  { kind: "peer"; peer: PeerWitness } |
  { kind: "query"; query: QueryWitness }
);
type LinkedEvidence = Reference & CasePresence & SavedEvidence;
type NativeReceipt = { source: string; selector: string; command: string[] };
type NativeDocument = {
  starstream_revision: string;
  executed?: (NativeReceipt & { result: string })[];
  ci_only?: (NativeReceipt & { registration: string; execution: string })[];
  native_ledger?: { source: string; passed: string[]; command: string[] };
};
export type NativeReleaseAssertion = {
  source: string;
  selector: string;
  scope: "target-delta" | "original";
};
export type NativeReleaseStatus = NativeReleaseAssertion & { status: "passed" | "ci-registered" | "missing" };
type Row = {
  source: string;
  selector: string;
  disposition: Disposition;
  observation: string;
  owner?: string;
  obligations?: string[];
  nativeEvidence?: string;
  nativeEvidenceAvailable: boolean;
  nativeReceipt?: "passed" | "ci-registered";
  intendedRejection?: boolean;
  fixtureReady: boolean;
  krsVerified: boolean;
  links: LinkedEvidence[];
} & SavedEvidence & Pick<CasePresence, "present" | "inputReady">;
export type ReferenceFamilyReport = {
  id: "target-delta" | "native-boundary";
  revision: string;
  denominator: number;
  present: number;
  fixtureReady: number;
  inputReady: number;
  savedRun: number;
  compared: number;
  agreed: number;
  krsVerified: number;
  nativePassed: number;
  nativeCiRegistered: number;
  rows: Row[];
};

const workspace = import.meta.dir;
const repository = resolve(workspace, "../..");
const noEvidence = { savedRun: false, compared: false, agreed: false };

function releaseCommand(source: string, selector: string, command: string[]) {
  const separator = command.indexOf("--");
  if (separator < 0 || command[0] !== "cargo" || command[1] !== "test") return false;
  const build = command.slice(2, separator);
  const [exact, test, ...harnessFlags] = command.slice(separator + 1);
  const packageFlag = build.findIndex((argument) => argument === "-p" || argument === "--package");
  const testFlag = build.indexOf("--test");
  return build.includes("--locked") && build.includes("--release") && !build.includes("--no-run") &&
    packageFlag >= 0 && build[packageFlag + 1] === source.split("/")[0] &&
    testFlag >= 0 && build[testFlag + 1] === basename(source, ".rs") &&
    exact === "--exact" && test === selector &&
    harnessFlags.every((flag) => flag === "--ignored" || flag === "--include-ignored" || flag === "--nocapture");
}

function nativeReceipt(document: NativeDocument, source: string, selector: string, release = false): Row["nativeReceipt"] {
  const exact = ({ source: path, selector: name, command }: NativeReceipt) =>
    source === path && selector === name && (release
      ? releaseCommand(source, selector, command)
      : command.some((argument) => argument === selector || argument === `^${selector}$`));
  if (document.executed?.some((row) => exact(row) && (release ? row.result === "1 passed" : /^1 pass(?:ed|ing)$/.test(row.result)))) {
    return "passed";
  }
  if (!release && document.native_ledger?.source === source && document.native_ledger.passed.includes(selector) &&
      document.native_ledger.command.includes(selector)) return "passed";
  if (document.ci_only?.some((row) => exact(row) && row.registration && row.execution === "pending")) return "ci-registered";
  return undefined;
}

export async function auditNativeReleaseAssertions(
  assertions: NativeReleaseAssertion[], target: string, receipt: string | undefined,
): Promise<NativeReleaseStatus[]> {
  if (!assertions.length) return [];
  const path = receipt && resolve(repository, receipt);
  const document = path && await Bun.file(path).exists() ? await readToml<NativeDocument>(path) : undefined;
  if (document && document.starstream_revision !== target) throw new Error(`Wrong native release receipt revision in ${receipt}`);
  return assertions.map((assertion) => {
    const status = document ? nativeReceipt(document, assertion.source, assertion.selector, true) : undefined;
    return { ...assertion, status: status ?? "missing" };
  });
}

async function fileSha256(file: string): Promise<string> {
  return new Bun.CryptoHasher("sha256").update(await Bun.file(file).arrayBuffer()).digest("hex");
}

function caseReference(reference: string): Reference {
  const delimiter = reference.indexOf(":");
  if (delimiter < 1 || delimiter === reference.length - 1) throw new Error(`Invalid target case reference ${reference}`);
  return { kind: "compare", corpus: reference.slice(0, delimiter), program: reference.slice(delimiter + 1) };
}

function namedReferences(evidence: {
  peer_evidence?: PeerWitness[]; comparison_evidence?: ComparisonWitness[]; query_evidence?: QueryWitness[];
}): Reference[] {
  return [
    ...(evidence.peer_evidence ?? []).map((peer) =>
      ({ kind: "peer", corpus: peer.corpus, program: peer.program, peer }) as const),
    ...(evidence.comparison_evidence ?? []).map((comparison) =>
      ({ kind: "compare", corpus: comparison.corpus, program: comparison.program, comparison }) as const),
    ...(evidence.query_evidence ?? []).map((query) =>
      ({ kind: "query", corpus: query.corpus, program: query.program, query }) as const),
  ];
}

function linkReader(corpora: Record<string, string>, issues: SavedEvidenceIssue[], preloaded?: Witnesses) {
  const directories = new Map(Object.entries(corpora).map(([alias, path]) =>
    [alias, relative(workspace, dirname(resolve(repository, path)))]));
  const corpus = corpusReader(corpora, issues, preloaded);
  const cachedPatterns = new Map<string, Promise<{ id: string; programs?: string[] }[]>>();

  async function patternFound(flow: Flow, directory: string, { pattern, program }: QueryWitness) {
    for (const { files } of flow.patterns ?? []) {
      for await (const file of new Bun.Glob(files).scan({ cwd: directory, onlyFiles: true })) {
        const path = join(directory, file);
        let pending = cachedPatterns.get(path);
        if (!pending) {
          pending = readToml<{ pattern: { id: string; programs?: string[] }[] }>(path).then(({ pattern }) => pattern);
          cachedPatterns.set(path, pending);
        }
        if ((await pending).some(({ id, programs }) => id === pattern &&
          (programs === undefined || programs.some((glob) => new Bun.Glob(glob).match(program))))) return true;
      }
    }
    return false;
  }

  return async (reference: Reference): Promise<LinkedEvidence> => {
    const { corpus: alias, program } = reference;
    const absent = (reason: string, files?: string[]) =>
      ({ ...reference, ...missingProgram(reason, files), ...noEvidence });
    const directory = reference.kind === "input" ? alias : directories.get(alias);
    if (reference.kind === "input" && (isAbsolute(alias) || alias.split("/").some((part) =>
      !part || part === "." || part === ".." || part.includes("\\")))) return absent("invalid input corpus path");
    if (!directory) return absent("lock alias is absent from the inventory");
    if (reference.kind === "input") {
      const manifest = join(workspace, directory, "FLOW.toml");
      if (!await Bun.file(manifest).exists()) return absent("proof input manifest missing", [manifest]);
      if (await fileSha256(manifest) !== reference.flow_sha256) {
        return absent("pinned proof input manifest digest mismatch", [manifest]);
      }
    }
    const { flow, witnesses } = await corpus(directory);
    if (!flow) return absent("corpus manifest missing", [join(workspace, directory, "FLOW.toml")]);
    const root = resolve(workspace, directory, flow.corpus?.root ?? ".");
    const found = await findProgram(root, program, flow, true);
    if ("unavailable" in found && found.unavailable) return absent("case document unavailable", [found.unavailable]);
    if (!found.program) return absent("exact program declaration missing");
    const registration = await checkProgramInputs(found.program, root, flow, found.document ? [found.document] : [], found.root);
    if (!registration.present) return { ...reference, ...registration, ...noEvidence };
    if (reference.kind === "input") {
      const pinnedHarnessInput = registration.reason === "native harness registration" && !registration.missingInputs.length;
      if (!registration.inputReady && !pinnedHarnessInput) {
        return absent(registration.reason ?? "registered proof input unavailable", registration.missingInputs);
      }
      const { requiredInputs } = registration;
      if (!requiredInputs.length || Object.keys(reference.sha256).length !== requiredInputs.length) {
        return absent("incomplete proof input digests");
      }
      for (const file of requiredInputs) {
        const digest = reference.sha256[relative(repository, file)];
        if (await fileSha256(file) !== digest) return absent("pinned proof input digest mismatch", [file]);
      }
      return { ...reference, ...registration, ...noEvidence, inputReady: true, reason: "proof observation pending" };
    }
    const peers = reference.kind === "peer" ? [reference.peer] : [];
    const comparisons = reference.kind === "compare" ?
      (reference.comparison ? [reference.comparison] : undefined) : [];
    if (peers.some(({ check, subjects }) => !flow.check?.some((row) => row.name === check &&
      row.subjects.length === subjects.length && subjects.every((subject) => row.subjects.includes(subject)) &&
      flow.projection?.some(({ name, relation }) => name === row.projection && relation !== "snapshot")))) {
      return { ...reference, ...registration, inputReady: false, ...noEvidence, reason: "exact independent peer check missing" };
    }
    if (reference.kind === "query" && !await patternFound(flow, join(workspace, directory), reference.query)) {
      return { ...reference, ...registration, inputReady: false, ...noEvidence, reason: "pattern does not select the exact program" };
    }
    if (reference.kind === "compare" && !flow.implementation?.some(({ name, views }) =>
      (!reference.comparison || name === reference.comparison.implementation) &&
      views.some(({ projection, required }) => required && (!reference.comparison || projection === reference.comparison.view) &&
        flow.projection?.some(({ name, relation }) => name === projection && relation !== "snapshot")))) {
      return { ...reference, ...registration, inputReady: false, ...noEvidence, reason: "exact independent comparison view missing" };
    }
    const evidence = savedEvidence(program, flow, alias, witnesses, peers, comparisons, reference.kind === "query" ? [reference.query] : []);
    // An exact peer check can carry native selector metadata alongside its runnable inputs.
    const readyPeer = reference.kind === "peer" && registration.reason === "native harness registration" &&
      registration.missingInputs.length === 0;
    return {
      ...reference, ...registration, ...evidence,
      inputReady: registration.inputReady || readyPeer,
      agreed: reference.kind === "query" ? evidence.savedRun : evidence.agreed,
      reason: (readyPeer ? undefined : registration.reason) ?? (evidence.savedRun ? undefined : "saved independent witness missing"),
    };
  };
}

function linkedResults(disposition: Disposition, links: LinkedEvidence[]) {
  const present = links.length > 0 && links.every(({ present }) => present);
  const fixtures = links.filter(({ kind }) => kind === "input");
  const observations = links.filter(({ kind }) => kind !== "input");
  const observable = present && observations.length > 0;
  const inputReady = observable && observations.every(({ inputReady }) => inputReady);
  const fixtureReady = fixtures.length ? fixtures.every(({ inputReady }) => inputReady) : inputReady;
  const savedRun = observations.some(({ savedRun }) => savedRun);
  const verifiedScope = disposition === "verified" && observable;
  const krsVerified = verifiedScope && observations.every(({ agreed }) => agreed);
  const comparisons = observations.filter(({ kind }) => kind === "compare" || kind === "peer");
  const compared = verifiedScope && comparisons.length > 0 && comparisons.every((link) => link.compared);
  return {
    present, fixtureReady, inputReady, savedRun, krsVerified, compared,
    agreed: krsVerified && compared,
  };
}

function summarize(id: ReferenceFamilyReport["id"], revision: string, rows: Row[]): ReferenceFamilyReport {
  return {
    id, revision, denominator: rows.length, rows,
    present: rows.filter(({ present }) => present).length,
    fixtureReady: rows.filter(({ fixtureReady }) => fixtureReady).length,
    inputReady: rows.filter(({ inputReady }) => inputReady).length,
    savedRun: rows.filter(({ savedRun }) => savedRun).length,
    compared: rows.filter(({ compared }) => compared).length,
    agreed: rows.filter(({ agreed }) => agreed).length,
    krsVerified: rows.filter(({ krsVerified }) => krsVerified).length,
    nativePassed: rows.filter(({ nativeReceipt }) => nativeReceipt === "passed").length,
    nativeCiRegistered: rows.filter(({ nativeReceipt }) => nativeReceipt === "ci-registered").length,
  };
}

export async function auditTargetPresence(
  migration: TargetMigration, target: ReferenceTarget, owners: Set<string>, obligations: Set<string>,
  corpora: Record<string, string>, preloaded?: Witnesses,
) {
  if (migration.baseline !== target.previous_native_census || migration.target !== target.starstream) {
    throw new Error("The upstream assertion delta must use the roadmap's reference revisions");
  }
  const issues: SavedEvidenceIssue[] = [];
  const evidence = linkReader(corpora, issues, preloaded);
  const receipts = new Map<string, Promise<NativeDocument>>();
  const seen = new Set<string>();
  const rows = await Promise.all(migration.target_delta.flatMap((delta) => {
    if (!owners.has(delta.owner) || !delta.obligations.length || delta.obligations.some((id) => !obligations.has(id))) {
      throw new Error(`The assertion delta for ${delta.native_source} needs a package owner and existing obligations`);
    }
    if (!delta.tests.length || !["pending", "native-quint-only", "verified"].includes(delta.evidence) ||
        !delta.observation || [delta.input_cases, delta.locked_cases, delta.locked_peers, delta.locked_queries].some((table) =>
          Object.keys(table ?? {}).some((selector) => !delta.tests.includes(selector)))) {
      throw new Error(`The assertion delta for ${delta.native_source} needs exact selectors and an evidence scope`);
    }
    return delta.tests.map(async (selector): Promise<Row> => {
      const source = delta.native_source;
      const key = JSON.stringify([source, selector]);
      if (seen.has(key)) throw new Error(`Duplicate changed native test ${source}::${selector}`);
      seen.add(key);
      const links = await Promise.all([
        ...(delta.input_cases?.[selector] ?? []).map((row) => ({ ...row, kind: "input" as const })),
        ...(delta.locked_cases?.[selector] ?? []).map(caseReference),
        ...namedReferences({ peer_evidence: delta.locked_peers?.[selector], query_evidence: delta.locked_queries?.[selector] }),
      ].map(evidence));
      const location = delta.native_evidence;
      const nativeEvidenceAvailable = !!location && await Bun.file(join(repository, location)).exists();
      let receipt: Row["nativeReceipt"];
      if (nativeEvidenceAvailable && location.endsWith(".toml")) {
        let pending = receipts.get(location);
        if (!pending) {
          pending = readToml<NativeDocument>(join(repository, location));
          receipts.set(location, pending);
        }
        const document = await pending;
        if (document.starstream_revision !== target.starstream) throw new Error(`Wrong native receipt revision in ${location}`);
        receipt = nativeReceipt(document, source, selector);
      }
      return {
        source, selector, disposition: delta.evidence, observation: delta.observation, owner: delta.owner,
        obligations: delta.obligations, nativeEvidence: location, nativeEvidenceAvailable, nativeReceipt: receipt, links,
        ...linkedResults(delta.evidence, links),
      };
    });
  }));
  return { report: summarize("target-delta", target.starstream, rows), issues };
}

export async function auditBoundaryPresence(
  revision: string, baseline: BoundaryBaseline, observedSuites: { source: string; passed: string[] }[],
  mappings: BoundaryMapping[], observations: MappedObservation[], corpora: Record<string, string>,
) {
  const { source, passed } = baseline;
  if (new Set(passed).size !== passed.length || baseline.intended_rejection.some((selector) => !passed.includes(selector))) {
    throw new Error("Invalid supplemental native boundary census");
  }
  const primary = new Set(observedSuites.filter((suite) => suite.source === source).flatMap(({ passed }) => passed));
  const suite = `${source.split("/")[0]}/${basename(source, ".rs")}`;
  const issues: SavedEvidenceIssue[] = [];
  const evidence = linkReader(corpora, issues);
  const rows = await Promise.all(passed.filter((selector) => !primary.has(selector)).map(async (selector): Promise<Row> => {
    const variants = mappings.filter(({ native_source, native_suite }) => native_source === source && (!native_suite || native_suite === suite))
      .flatMap(({ corpus, cases }) => cases.filter(({ test }) => test === selector)
        .map((row) => ({ ...row, corpus: row.corpus ?? corpus })));
    const scope = new Set(variants.flatMap(({ observations = [] }) => observations.filter((name) => name !== "native-harness-assertions")));
    const linked = observations.filter(({ native_source, native_suite, observation }) =>
      native_source === source && native_suite === suite && scope.has(observation))
      .flatMap(({ observation, cases }) => cases.filter((row) => row.selector === selector).map((row) => ({
        observation,
        refs: namedReferences(row).filter(({ corpus, program }) => corpora[corpus] && variants.some((variant) =>
          variant.case === program && variant.corpus === relative(workspace, dirname(resolve(repository, corpora[corpus]))) &&
          variant.observations?.includes(observation))),
      })));
    const complete = scope.size > 0 && [...scope].every((observation) =>
      linked.some((entry) => entry.observation === observation && entry.refs.length > 0));
    const references = [...new Map(linked.flatMap(({ refs }) => refs).map((ref) =>
      [JSON.stringify(ref), ref])).values()];
    const links = await Promise.all(references.map(evidence));
    const disposition = complete ? "verified" : "pending";
    return {
      source, selector, observation: [...scope].join(", "), disposition, links,
      nativeEvidence: "semantics/starstream-krs/docs/native-baseline.toml", nativeEvidenceAvailable: true, nativeReceipt: "passed",
      intendedRejection: baseline.intended_rejection.includes(selector),
      ...linkedResults(disposition, links),
    };
  }));
  return { report: summarize("native-boundary", revision, rows), issues };
}
