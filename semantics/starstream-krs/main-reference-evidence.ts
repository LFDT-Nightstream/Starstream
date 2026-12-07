import { dirname, join, relative } from "node:path";
import { hasComparisonWitness, hasPeerWitness, loadWitnesses, readToml } from "./kink-evidence";

type Pin = { starstream: string; k_rust: string };
export type CompletionTarget = Pin & { assertion_delta: string };
type Observation = { id: string; state: string; kinkCorpus?: string; kinkProgram?: string };
type Stage = { corpus: string } & (
  { view: string; implementation: string; check?: never } |
  { check: string; subjects: string[] }
);
type ParserCase = { id: string; source_sha256: string; native_end: "final" | "rejected" };
type ParserFlow = { program: { id: string; text: string }[] };
type FormalCommentReceipt = Pin & {
  historical_reference: string;
  comparison: {
    native_snapshot_projection: string;
    different_acceptance_projection: string;
    normalized_ast_projection: string;
    same_native_diagnostics: number;
    shared_normalized_asts: number;
    flow_sha256: string;
    historical_lock_sha256: string;
  };
  query: { named_claims_hit: number; patterns_sha256: string };
  native_refusal: {
    id: string; source_sha256: string; snapshot_sha256: string; message: string;
    krs_pattern: string; krs_claim: string; krs_ast: string;
  }[];
  erased_comment_control: { id: string; source_sha256: string }[];
};
type Delta = {
  previous: string;
  target: string;
  k_rust: string;
  selectors: { suite: string; name: string; observations: Observation[] }[];
  pre_bitwise_cohorts: {
    id: string;
    completionTargetReceipt?: string;
    partialCompletionTargetReceipts?: string[];
    pending_reconciliation?: string;
  }[];
  bitwise_stage: Stage[];
  checked_facts: { corpus: string; check: string; subjects: string[] };
  original_parser: {
    corpus: string;
    original_corpus: string;
    acceptance: { view: string; implementation: string };
    ast: { view: string; implementation: string };
    assertion_audit: {
      native_suite: string;
      native_log_sha256: string;
      debug_snapshot_count: number;
      debug_snapshot_bundle_sha256: string;
      admission_only_success: string[];
      admission_only_rejection: string[];
    };
    pending_layout?: { selector: string; source: string; native_observed_range: [number, number]; missing: string }[];
  };
  formal_comment_placement: { corpus: string; implementation: string; receipt: string };
  original_event_imports: { corpus: string; check: string; subjects: string[]; programs: string[] };
};

type HashedFile = { path: string; sha256: string; revision?: string };
type CohortReceipt = Pin & {
  comparison: {
    check?: string;
    peer?: { check: string; subjects: string[] }[];
    snapshot_projection?: string;
    snapshot_implementation?: string;
    peer_checks: number;
    native_snapshots: number;
    flow_sha256: string;
    historical_lock_sha256?: string;
    lock_sha256?: string;
  };
  fixture: HashedFile[];
  observer_source?: HashedFile[];
  program: { id: string; request_sha256?: string }[];
};

type CohortFlow = {
  program: { id: string }[];
  check: { name: string; subjects: string[]; required?: boolean }[];
  projection: { name: string; relation?: string }[];
  implementation: { name: string; views: { projection: string; required?: boolean }[] }[];
};

function cohortObservations(receipt: CohortReceipt, flow: CohortFlow) {
  const declarations = flow.check.filter(({ required }) => required !== false);
  const { check, peer, snapshot_projection: view, snapshot_implementation } = receipt.comparison;
  const legacy = declarations.find(({ name }) => name === check);
  const peers = peer ?? (legacy ? [{ check: legacy.name, subjects: legacy.subjects }] : []);
  const checks = new Set(peers.map(row => row.check));
  const peersMatch = !(check && peer) && peers.length > 0 && peers.length === checks.size &&
    declarations.length === checks.size && declarations.every(row => {
      const subjects = peers.find(peer => peer.check === row.name)?.subjects;
      return subjects?.length === row.subjects.length && subjects.length > 1 &&
        new Set(subjects).size === subjects.length && row.subjects.every(subject => subjects.includes(subject));
    });
  const snapshotViews = new Set(flow.projection.filter(({ relation }) => relation === "snapshot").map(({ name }) => name));
  const snapshots = flow.implementation.flatMap(({ name: implementation, views }) =>
    views.filter(({ projection, required }) => required !== false && snapshotViews.has(projection))
      .map(({ projection }) => ({ view: projection, implementation })));
  const snapshot = snapshots.find(row => row.view === view &&
    (snapshot_implementation ? row.implementation === snapshot_implementation :
      peers.some(({ subjects }) => subjects.includes(row.implementation))));
  const snapshotsMatch = view === undefined
    ? snapshot_implementation === undefined && snapshots.length === 0
    : snapshots.length === 1 && snapshot !== undefined;
  return { peers, snapshot, valid: peersMatch && snapshotsMatch };
}

async function auditCohortReceipt(pin: Pin, id: string, path: string) {
  const repository = join(import.meta.dir, "../..");
  const receiptPath = join(import.meta.dir, "docs", path);
  const directory = dirname(receiptPath);
  const flowPath = join(directory, "FLOW.toml");
  const lockPath = join(directory, "kink.lock");
  const [receipt, flow, witnesses] = await Promise.all([
    readToml<CohortReceipt>(receiptPath),
    readToml<CohortFlow>(flowPath),
    loadWitnesses({ [id]: relative(repository, lockPath) }),
  ]);
  const { flow_sha256, historical_lock_sha256, lock_sha256 } = receipt.comparison;
  const { peers, snapshot, valid } = cohortObservations(receipt, flow);
  const programs = new Set(receipt.program.map(({ id }) => id));
  const files = [
    { path: flowPath, sha256: flow_sha256 }, { path: lockPath, sha256: lock_sha256 ?? historical_lock_sha256 },
    ...[...receipt.fixture, ...(receipt.observer_source ?? [])]
      .map(({ path, sha256, revision }) => ({ path: join(repository, path), sha256, revision })),
  ];
  const sameFiles = await Promise.all(files.map(async ({ path, sha256, revision }) =>
    Bun.CryptoHasher.hash("sha256", revision
      ? Bun.spawnSync(["git", "-C", repository, "show", `${revision}:${relative(repository, path)}`]).stdout
      : await Bun.file(path).arrayBuffer(), "hex") === sha256));
  const requiredSubjects = new Set(peers.flatMap(({ subjects }) => subjects));
  if (receipt.starstream !== pin.starstream || receipt.k_rust !== pin.k_rust || !valid ||
      !receipt.fixture.length || sameFiles.some((same) => !same) || !programs.size || programs.size !== receipt.program.length ||
      programs.size * peers.length !== receipt.comparison.peer_checks ||
      (snapshot ? programs.size : 0) !== receipt.comparison.native_snapshots ||
      programs.size !== flow.program.length || flow.program.some(({ id }) => !programs.has(id)) ||
      [...programs].some(program =>
        peers.some(peer => !hasPeerWitness(witnesses, { corpus: id, program, ...peer })) ||
        (snapshot && !hasComparisonWitness(witnesses, { corpus: id, program, ...snapshot }, "final"))) ||
      receipt.program.some(({ id: program, request_sha256 }) => request_sha256 !== undefined &&
        [...requiredSubjects].some(implementation => !witnesses.get(id)?.comparisons.some(row =>
          row.program === program && row.implementation === implementation && row.request_sha256 === request_sha256)))) {
    throw new Error(`Invalid completion reconciliation receipt for ${id}`);
  }
}

async function auditEarlierCohorts(pin: Pin, cohorts: Delta["pre_bitwise_cohorts"]) {
  if (!cohorts.length || new Set(cohorts.map(({ id }) => id)).size !== cohorts.length) {
    throw new Error("Expected distinct earlier completion-delta cohorts");
  }
  const pending = [];
  for (const { id, completionTargetReceipt, partialCompletionTargetReceipts = [], pending_reconciliation: reason } of cohorts) {
    const receipts = completionTargetReceipt ? [completionTargetReceipt, ...partialCompletionTargetReceipts] : partialCompletionTargetReceipts;
    if (new Set(receipts).size !== receipts.length || Boolean(completionTargetReceipt) === Boolean(reason?.trim())) {
      throw new Error(`Invalid completion reconciliation disposition for ${id}`);
    }
    await Promise.all(receipts.map(path => auditCohortReceipt(pin, id, path)));
    if (reason) pending.push({ id, reason, receipts: partialCompletionTargetReceipts });
  }
  return { pending, total: cohorts.length };
}

function agreement(total: number, missing: string[]) {
  return { total, agreed: total - missing.length, missing };
}

async function auditFormalCommentPlacement(pin: Pin, previous: string, settings: Delta["formal_comment_placement"]) {
  const { corpus, implementation, receipt: receiptName } = settings;
  const directory = join(import.meta.dir, corpus);
  const [receipt, flow, patterns] = await Promise.all([
    readToml<FormalCommentReceipt>(join(directory, receiptName)),
    readToml<ParserFlow>(join(directory, "FLOW.toml")),
    readToml<{ pattern: { id: string; programs: string[] }[] }>(join(directory, "PATTERNS.toml")),
  ]);
  const hash = (bytes: string | ArrayBuffer) => Bun.CryptoHasher.hash("sha256", bytes, "hex");
  const comparison = receipt.comparison;
  const { native_refusal: refusals, erased_comment_control: controls } = receipt;
  const sources = new Map(flow.program.map(({ id, text }) => [id, text]));
  const cases = [...refusals, ...controls];
  if (receipt.starstream !== pin.starstream || receipt.k_rust !== pin.k_rust ||
      receipt.historical_reference !== previous || comparison.same_native_diagnostics !== refusals.length ||
      receipt.query.named_claims_hit !== refusals.length || comparison.shared_normalized_asts !== controls.length ||
      !refusals.length || !controls.length || new Set(cases.map(({ id }) => id)).size !== cases.length ||
      cases.length !== sources.size || cases.length !== flow.program.length ||
      cases.some(({ id, source_sha256 }) => !sources.has(id) || hash(sources.get(id)!) !== source_sha256)) {
    throw new Error("Invalid completion-target formal-comment source evidence");
  }
  const files = [
    ["FLOW.toml", comparison.flow_sha256], ["kink.lock", comparison.historical_lock_sha256],
    ["PATTERNS.toml", receipt.query.patterns_sha256],
    ...refusals.map(({ id, snapshot_sha256 }) => [join("snapshots", comparison.native_snapshot_projection, id + ".json"), snapshot_sha256]),
  ];
  await Promise.all(files.map(async ([file, expected]) => {
    if (hash(await Bun.file(join(directory, file)).arrayBuffer()) !== expected) {
      throw new Error(`Formal-comment completion evidence changed in ${file}`);
    }
  }));
  const corpora = { [corpus]: join("semantics", "starstream-krs", corpus, "kink.lock") };
  const witnesses = await loadWitnesses(corpora);
  const lock = witnesses.get(corpus)!;
  await Promise.all(refusals.map(async ({ id, krs_pattern, krs_claim, krs_ast, message }) => {
    const witness = { corpus, implementation, program: id, view: comparison.native_snapshot_projection };
    const cases = lock.comparisons.filter((row) => row.program === id && row.implementation === implementation);
    const snapshot = cases.find(({ view }) => view === comparison.native_snapshot_projection);
    const discrepancy = cases.find(({ view }) => view === comparison.different_acceptance_projection);
    const admission = JSON.parse(discrepancy?.difference ?? "{}");
    const native = await Bun.file(join(directory, "snapshots", comparison.native_snapshot_projection, id + ".json")).json();
    // The full query receipt supplies each claimed program. An existential
    // lock may keep another program that reaches the same normalized AST.
    const pattern = patterns.pattern.find((row) => row.id === krs_pattern);
    if (!hasComparisonWitness(witnesses, witness, "rejected") ||
        !snapshot?.request_sha256 || !discrepancy || snapshot.request_sha256 !== discrepancy.request_sha256 ||
        discrepancy.required || discrepancy.verdict !== "different" ||
        admission.definition !== "accepts" || admission.implementation !== "rejects" ||
        native.answer !== "rejected" || native.message !== message ||
        krs_claim !== "holds" || !krs_ast.trim() || !pattern?.programs.includes(id) ||
        !lock.queries.some((query) => query.id === krs_pattern && query.status === "hit")) {
      throw new Error(`Invalid paired formal-comment evidence on ${id}`);
    }
  }));
  const missingControls = controls.filter(({ id }) => !hasComparisonWitness(witnesses, {
    corpus, implementation, program: id, view: comparison.normalized_ast_projection,
  }, "final")).map(({ id }) => id);
  return { witnessedRefusals: refusals.length, controls: agreement(controls.length, missingControls) };
}

export async function auditMainReferenceEvidence(prior: Pin, pin: CompletionTarget) {
  const delta = await readToml<Delta>(join(import.meta.dir, "docs", pin.assertion_delta));
  if (delta.previous !== prior.starstream || delta.target !== pin.starstream ||
      delta.k_rust !== prior.k_rust || delta.k_rust !== pin.k_rust) {
    throw new Error("Completion delta does not connect the previous reference and completion pins");
  }
  const selectors = delta.selectors.map(({ suite, name }) => `${suite}::${name}`);
  if (!selectors.length || new Set(selectors).size !== selectors.length ||
      delta.selectors.some(({ observations }) => !observations.length)) {
    throw new Error("Expected distinct completion delta selectors with scoped observations");
  }
  const observations = delta.selectors.flatMap(({ observations }) => observations);
  if (new Set(observations.map(({ id }) => id)).size !== observations.length) {
    throw new Error("Duplicate main revision assertion IDs");
  }

  const repository = join(import.meta.dir, "../..");
  const parser = delta.original_parser;
  const events = delta.original_event_imports;
  const locks = [...delta.bitwise_stage, delta.checked_facts, parser, events].map(({ corpus }) =>
    [corpus, relative(repository, join(import.meta.dir, corpus, "kink.lock"))]);
  const witnesses = await loadWitnesses(Object.fromEntries(locks));
  const stages = new Map(delta.bitwise_stage.map((stage) => [stage.corpus, stage]));
  const missing = observations.flatMap(({ id, state, kinkCorpus, kinkProgram }) => {
    const stage = kinkCorpus && stages.get(kinkCorpus);
    if (state !== "joined-locked" || !stage || !kinkProgram) return [id];
    const program = kinkProgram;
    const holds = stage.check === undefined
      ? hasComparisonWitness(witnesses, { ...stage, program })
      : hasPeerWitness(witnesses, { ...stage, program });
    return holds ? [] : [id];
  });
  const facts = await readToml<{ starstream: string; case: { id: string }[] }>(
    join(import.meta.dir, delta.checked_facts.corpus, "SOURCES.toml"),
  );
  if (facts.starstream !== pin.starstream || new Set(facts.case.map(({ id }) => id)).size !== facts.case.length) {
    throw new Error("Invalid completion-target checked facts inventory");
  }
  const missingFacts = facts.case.filter(({ id }) =>
    !hasPeerWitness(witnesses, { ...delta.checked_facts, program: id })).map(({ id }) => id);

  const [parserSources, parserFlow, originalFlow, eventFlow] = await Promise.all([
    readToml<{ starstream: string; case: ParserCase[] }>(join(import.meta.dir, parser.corpus, "SOURCES.toml")),
    readToml<ParserFlow>(join(import.meta.dir, parser.corpus, "FLOW.toml")),
    readToml<ParserFlow>(join(import.meta.dir, parser.original_corpus, "FLOW.toml")),
    readToml<{ program: { id: string }[] }>(join(import.meta.dir, events.corpus, "FLOW.toml")),
  ]);
  const parserPrograms = new Map(parserFlow.program.map(({ id, text }) => [id, text]));
  const originalPrograms = new Map(originalFlow.program.map(({ id, text }) => [id, text]));
  const caseIds = new Set(parserSources.case.map(({ id }) => id));
  if (parserSources.starstream !== pin.starstream || caseIds.size !== parserSources.case.length ||
      !caseIds.size || parserPrograms.size !== parserFlow.program.length || originalPrograms.size !== originalFlow.program.length ||
      caseIds.symmetricDifference(new Set(parserPrograms.keys())).size ||
      caseIds.symmetricDifference(new Set(originalPrograms.keys())).size) {
    throw new Error("Invalid completion-target parser source registrations");
  }
  for (const { id, source_sha256, native_end } of parserSources.case) {
    const text = parserPrograms.get(id);
    if (typeof text !== "string" || originalPrograms.get(id) !== text ||
        Bun.CryptoHasher.hash("sha256", text, "hex") !== source_sha256 ||
        (native_end !== "final" && native_end !== "rejected")) {
      throw new Error(`Invalid completion-target parser source or admission outcome for ${id}`);
    }
  }
  const accepted = parserSources.case.filter(({ native_end }) => native_end === "final");
  const missingAdmission = parserSources.case.filter(({ id, native_end }) =>
    !hasComparisonWitness(witnesses, { corpus: parser.corpus, ...parser.acceptance, program: id }, native_end)).map(({ id }) => id);
  const missingAst = accepted.filter(({ id }) =>
    !hasComparisonWitness(witnesses, { corpus: parser.corpus, ...parser.ast, program: id }, "final")).map(({ id }) => id);
  const pendingLayout = parser.pending_layout ?? [];
  if (new Set(pendingLayout.map(({ selector }) => selector)).size !== pendingLayout.length) {
    throw new Error("Duplicate pending parser layout assertions");
  }
  for (const { selector, source, native_observed_range: [start, end], missing } of pendingLayout) {
    const program = parserPrograms.get(selector);
    if (program === undefined || !Number.isSafeInteger(start) || start < 0 || end !== start + Buffer.byteLength(source) ||
        !Buffer.from(program).subarray(start, end).equals(Buffer.from(source)) || !missing.trim()) {
      throw new Error(`Invalid original parser layout observation for ${selector}`);
    }
  }
  const { completion_target_core: nativeCore } = await readToml<{
    completion_target_core: { starstream: string; census: string; static_log_sha256: string };
  }>(join(import.meta.dir, "docs/native-baseline.toml"));
  const nativeCensus = await readToml<{ starstream: string; suite: { id: string; passed: string[] }[] }>(
    join(import.meta.dir, "docs", nativeCore.census),
  );
  const assertionAudit = parser.assertion_audit;
  const passed = new Set(nativeCensus.suite.find(({ id }) => id === assertionAudit.native_suite)?.passed);
  const admitted = new Set(accepted.map(({ id }) => id));
  const withoutSnapshots = [...assertionAudit.admission_only_success, ...pendingLayout.map(({ selector }) => selector)];
  const rejected = new Set(parserSources.case.filter(({ native_end }) => native_end === "rejected").map(({ id }) => id));
  if (nativeCore.starstream !== pin.starstream || nativeCensus.starstream !== pin.starstream ||
      nativeCore.static_log_sha256 !== assertionAudit.native_log_sha256 ||
      [...caseIds].some((id) => !passed.has(id)) ||
      new Set(withoutSnapshots).size !== withoutSnapshots.length ||
      withoutSnapshots.some((id) => !admitted.has(id)) ||
      assertionAudit.debug_snapshot_count !== admitted.size - withoutSnapshots.length ||
      !/^[0-9a-f]{64}$/.test(assertionAudit.debug_snapshot_bundle_sha256) ||
      rejected.size !== assertionAudit.admission_only_rejection.length ||
      rejected.symmetricDifference(new Set(assertionAudit.admission_only_rejection)).size) {
    throw new Error("Invalid completion-target native parser assertion audit");
  }

  const eventIds = new Set(events.programs);
  const registeredEvents = new Set(eventFlow.program.map(({ id }) => id));
  if (!eventIds.size || eventIds.size !== events.programs.length || registeredEvents.size !== eventFlow.program.length ||
      eventIds.symmetricDifference(registeredEvents).size) {
    throw new Error("Invalid original event import source registrations");
  }
  const missingEvents = events.programs.filter((program) => !hasPeerWitness(witnesses, { ...events, program }));
  const formalCommentPlacement = await auditFormalCommentPlacement(pin, delta.previous, delta.formal_comment_placement);
  const earlierCohorts = await auditEarlierCohorts(pin, delta.pre_bitwise_cohorts);
  return {
    bitwise: { total: observations.length, agreed: observations.length - missing.length, missing, selectors },
    checkedFacts: agreement(facts.case.length, missingFacts),
    originalParser: {
      admission: agreement(parserSources.case.length, missingAdmission),
      ast: agreement(accepted.length, missingAst),
      nativeAssertions: caseIds.size,
      debugSnapshots: assertionAudit.debug_snapshot_count,
      pendingLayout,
    },
    originalEventImports: agreement(events.programs.length, missingEvents),
    formalCommentPlacement,
    earlierCohorts,
  };
}
