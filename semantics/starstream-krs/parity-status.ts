import { join } from "node:path";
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
import { auditTargetPresence, type TargetMigration } from "./upstream-reference-presence.ts";
import { auditUpstreamPresence } from "./upstream-presence.ts";
import {
  auditDeclaredUtxoStorage, auditEmbeddedOutputContexts, auditSingleFileComponentObservations,
  auditWorkspaceComponentObservations, auditWrittenTypeOrigins,
} from "./upstream-artifact-presence.ts";
import { auditMainReferenceEvidence, type CompletionTarget } from "./main-reference-evidence.ts";
import { verifyBooleanTupleLetElseShadowDisposition, verifyRecordLetElseShadowDisposition } from "./let-else-shadow-evidence.ts";

type Obligation = {
  id: string;
  phase: string;
  status: string;
  reference_revision?: string;
  evidence?: string[];
  comparison_evidence?: ComparisonWitness[];
  peer_evidence?: PeerWitness[];
  query_evidence?: QueryWitness[];
  upstream_tests?: string[];
  historical_evidence?: string[];
  native_defect?: { case: string; expectation: string; message_contains: string };
  paired_native_defect?: PairedNativeDefect;
};
type Inventory = {
  baseline: { starstream: string; k_rust: string };
  corpora: Record<string, string>;
  historical_corpora: Record<string, string>;
  obligation: Obligation[];
};
type Roadmap = {
  completion_target: CompletionTarget;
  reference_target: { starstream: string; k_rust: string; previous_native_census: string; assertion_delta: string };
  measurement: { statuses: string[] };
  milestone: { id: string }[];
  package_gate: { id: string }[];
};
type Assertions = { suite: { path: string; tests: { name: string; evidence: string[] }[] }[] };
const docs = join(import.meta.dir, "docs");

function indexPrograms(witnesses: Awaited<ReturnType<typeof loadWitnesses>>) {
  return new Map([...witnesses].map(([corpus, { agreeing }]) => [corpus, new Set(agreeing.map((row) => row.program))]));
}

function hasWitness(witnesses: Map<string, Set<string>>, reference: string): boolean {
  const delimiter = reference.indexOf(":");
  if (delimiter < 0) return false;
  return witnesses.get(reference.slice(0, delimiter))?.has(reference.slice(delimiter + 1)) ?? false;
}

const { values } = parseArgs({
  options: {
    "missing-historical": { type: "boolean" },
    "require-complete": { type: "boolean" },
    help: { type: "boolean", short: "h" },
  },
});
if (values.help) {
  console.log("Usage: bun parity-status.ts [--missing-historical] [--require-complete]");
  process.exit(0);
}

const [inventory, roadmap, assertions] = await Promise.all([
  readToml<Inventory>(join(docs, "parity-inventory.toml")),
  readToml<Roadmap>(join(docs, "semantics-roadmap.toml")),
  readToml<Assertions>(join(docs, "upstream-assertions.toml")),
]);
const [currentRows, historicalRows] = await Promise.all([
  loadWitnesses(inventory.corpora),
  loadWitnesses(inventory.historical_corpora),
]);
const [pairedDefects, ...shadowDefects] = await Promise.all([
  verifyPairedNativeDefects(inventory.corpora, inventory.obligation, currentRows),
  verifyRecordLetElseShadowDisposition(inventory.obligation),
  verifyBooleanTupleLetElseShadowDisposition(inventory.obligation),
]);
const verifiedDefects = new Set([...pairedDefects, ...shadowDefects.map(({ id }) => id)]);
const witnesses = indexPrograms(currentRows);
const historical = indexPrograms(historicalRows);
const currentExecution = currentRows.get("execution")?.agreeing;
const executionWitnesses = witnesses.get("execution");
const historicalCases = historical.get("execution");
if (!currentExecution || !executionWitnesses || !historicalCases) {
  throw new Error("Expected current and historical execution locks");
}

const { statuses } = roadmap.measurement;
const phases = new Set([...roadmap.milestone.map(({ id }) => id), "ledger"]);
const upstream = new Map(assertions.suite.flatMap(({ path, tests }) =>
  tests.map(({ name, evidence }) => [`${path}::${name}`, evidence] as const)));
const seen = new Set<string>();
const totals = new Map<string, Map<string, number>>();
const uncoveredWithHistory = new Map<string, number>();
const openObligations: string[] = [];
const recordedDefects: string[] = [];

for (const row of inventory.obligation) {
  const { id, phase, status, evidence = [], comparison_evidence: comparisons = [], peer_evidence: peers = [], query_evidence: queries = [],
    upstream_tests: selectors = [], historical_evidence: archived = [] } = row;
  if (seen.has(id) || !phases.has(phase) || !statuses.includes(status)) {
    throw new Error(`Invalid obligation ${id} (${phase}, ${status})`);
  }
  seen.add(id);

  for (const reference of evidence) {
    if (!hasWitness(witnesses, reference)) throw new Error(`${id} has no matching locked comparison for ${reference}`);
  }
  for (const witness of comparisons) {
    if (!hasComparisonWitness(currentRows, witness)) {
      throw new Error(`${id} lacks a locked ${witness.implementation} comparison in ${witness.corpus}:${witness.view} on ${witness.program}`);
    }
  }
  for (const witness of peers) {
    if (!hasPeerWitness(currentRows, witness)) {
      throw new Error(`${id} lacks a locked response from every subject of ${witness.corpus}:${witness.check} on ${witness.program}`);
    }
  }
  for (const witness of queries) {
    if (!hasQueryWitness(currentRows, witness)) {
      throw new Error(`${id} lacks a locked hit for ${witness.corpus}:${witness.pattern} on ${witness.program}`);
    }
  }
  for (const selector of selectors) {
    const cases = upstream.get(selector);
    if (!cases?.length || cases.some((id) => !executionWitnesses.has(id))) {
      throw new Error(`${id} lacks locked comparisons for ${selector}`);
    }
  }
  for (const reference of archived) {
    if (!hasWitness(historical, reference)) throw new Error(`${id} has no archived comparison for ${reference}`);
  }
  const executionWitness = evidence.some((reference) => !reference.startsWith("diagnostics:")) ||
    comparisons.some(({ corpus }) => corpus !== "diagnostics") ||
    peers.length > 0 || queries.length > 0 || selectors.length > 0;
  if (status === "verified" && !executionWitness) throw new Error(`${id} needs an independent KRS witness`);
  if (status === "native-defect" && !verifiedDefects.has(id) && row.native_defect?.case &&
      row.native_defect.expectation && row.native_defect.message_contains) {
    recordedDefects.push(id);
  }
  if (!verifiedDefects.has(id) && status !== "verified" && status !== "excluded") {
    openObligations.push(id);
  }

  const counts = totals.get(phase) ?? new Map<string, number>();
  counts.set(status, (counts.get(status) ?? 0) + 1);
  totals.set(phase, counts);
  if (status === "uncovered" && archived.length) {
    uncoveredWithHistory.set(phase, (uncoveredWithHistory.get(phase) ?? 0) + 1);
  }
}

const { baseline } = inventory;
const target = roadmap.reference_target;
if (baseline.starstream !== target.previous_native_census || baseline.k_rust !== target.k_rust) {
  throw new Error("Inventory evidence baseline does not match the original census pin of the reference audit");
}
const migration = await readToml<TargetMigration>(join(docs, target.assertion_delta));
const { report: changedTests } = await auditTargetPresence(
  migration, target, new Set(roadmap.package_gate.map(({ id }) => id)), seen, inventory.corpora, currentRows,
);
for (const row of changedTests.rows) {
  if (row.disposition === "verified" && !row.krsVerified) {
    const unresolved = row.links.filter(({ agreed }) => !agreed)
      .map(({ corpus, program, reason }) => `${corpus}:${program} (${reason ?? "no saved agreement"})`).join(", ");
    throw new Error(`${row.source}::${row.selector} lacks current exact locked evidence${unresolved ? `: ${unresolved}` : ""}`);
  }
}

const completionTarget = roadmap.completion_target;
const { bitwise, checkedFacts, originalParser, originalEventImports, formalCommentPlacement, earlierCohorts } =
  await auditMainReferenceEvidence(target, completionTarget);
console.log(`Completion target · Starstream ${completionTarget.starstream.slice(0, 12)} · k-rust ${completionTarget.k_rust.slice(0, 12)}`);
console.log(`Previous reference audit · Starstream ${target.starstream.slice(0, 12)} · k-rust ${target.k_rust.slice(0, 12)}`);
console.log(`Inventory evidence baseline · Starstream ${baseline.starstream.slice(0, 12)} · k-rust ${baseline.k_rust.slice(0, 12)}`);
console.log(`Completion-target bitwise assertions · ${bitwise.agreed}/${bitwise.total} with saved agreement`);
console.log(`Completion-target checked facts · ${checkedFacts.agreed}/${checkedFacts.total} with saved agreement`);
const originalCohorts = [
  ["original parser admission", originalParser.admission],
  ["original normalized AST", originalParser.ast],
  ["original event imports", originalEventImports],
  ["formal-comment controls", formalCommentPlacement.controls],
] as const;
for (const [label, { agreed, total }] of originalCohorts) {
  console.log(`Completion-target ${label} · ${agreed}/${total} with saved agreement`);
}
console.log(`Completion-target formal-comment refusals · ${formalCommentPlacement.witnessedRefusals} paired AST witnesses`);
console.log(`Earlier completion-delta cohorts · ${earlierCohorts.total - earlierCohorts.pending.length}/${earlierCohorts.total} with audited reconciliation`);
const blockers = [];
if (bitwise.missing.length) blockers.push(`${bitwise.missing.length} original bitwise assertions without saved agreement`);
if (checkedFacts.missing.length) blockers.push(`${checkedFacts.missing.length} checked source facts comparisons without saved agreement`);
for (const [label, { missing }] of originalCohorts) {
  if (missing.length) blockers.push(`${missing.length} ${label} comparisons without saved agreement`);
}
if (originalParser.pendingLayout.length) {
  blockers.push(`${originalParser.pendingLayout.length} original parser layout assertions awaiting independent evidence`);
}
if (earlierCohorts.pending.length) blockers.push(`${earlierCohorts.pending.length} earlier completion-delta cohorts awaiting audited reconciliation`);
if (openObligations.length) blockers.push(`${openObligations.length} open obligations`);
const unverifiedChangedTests = changedTests.rows.filter(({ krsVerified, nativeReceipt }) =>
  !krsVerified || nativeReceipt === "ci-registered");
if (unverifiedChangedTests.length) blockers.push(`${unverifiedChangedTests.length} changed native tests with pending verification`);
const upstreamPresence = values["require-complete"] ? await auditUpstreamPresence() : undefined;
const componentObservations = upstreamPresence && auditSingleFileComponentObservations(upstreamPresence.artifactFamilies);
const workspaceObservations = upstreamPresence && auditWorkspaceComponentObservations(upstreamPresence.artifactFamilies);
const outputContexts = upstreamPresence && auditEmbeddedOutputContexts(upstreamPresence.artifactFamilies);
const declaredStorage = upstreamPresence && auditDeclaredUtxoStorage(upstreamPresence.artifactFamilies);
const writtenTypeOrigins = upstreamPresence && auditWrittenTypeOrigins(upstreamPresence.artifactFamilies);
const pendingNativeRelease = upstreamPresence?.nativeReleaseAssertions.filter(({ status }) => status !== "passed") ?? [];
const classifiedAdditions = new Set([...bitwise.selectors, ...(upstreamPresence?.nativeOnlyCompletionSelectors ?? [])]);
const addedSelectors = new Set(upstreamPresence?.addedCompletionSelectors);
const unclassifiedAddedSelectors = addedSelectors.difference(classifiedAdditions);
const extraClassifications = upstreamPresence ? classifiedAdditions.difference(addedSelectors) : new Set<string>();
const removedSelectors = upstreamPresence?.removedCompletionSelectors ?? [];
const changedSelectorOutcomes = upstreamPresence?.changedCompletionSelectorOutcomes ?? [];
if (upstreamPresence) {
  if (!upstreamPresence.targetNativeCore) blockers.push("no validated native core census at the previous reference revision");
  const core = upstreamPresence.completionNativeCore;
  if (!core || core.passed !== core.total) blockers.push("no complete passing native core census at the completion revision");
  if (core) console.log(`Completion-target native core · ${core.passed}/${core.total} selectors across ${core.suites} suites`);
  if (unclassifiedAddedSelectors.size) blockers.push(`${unclassifiedAddedSelectors.size} unclassified completion-target native selectors`);
  if (extraClassifications.size) blockers.push(`${extraClassifications.size} completion classifications without an added selector`);
  if (removedSelectors.length) blockers.push(`${removedSelectors.length} removed native selectors without a completion disposition`);
  if (changedSelectorOutcomes.length) blockers.push(`${changedSelectorOutcomes.length} changed native selector outcomes without a completion disposition`);
  if (upstreamPresence.scope.unauditedRustPasses) blockers.push(`${upstreamPresence.scope.unauditedRustPasses} unaudited original selectors`);
  if (upstreamPresence.openSelectors.length) blockers.push(`${upstreamPresence.openSelectors.length} original selectors without saved agreement`);
  if (pendingNativeRelease.length) blockers.push(`${pendingNativeRelease.length} required native release assertions without a pass receipt`);
  if (upstreamPresence.savedEvidenceIssues.length) blockers.push(`${upstreamPresence.savedEvidenceIssues.length} upstream evidence issues`);
  for (const family of upstreamPresence.artifactFamilies) {
    if (family.agreed < family.denominator) blockers.push(`${family.denominator - family.agreed} cases without agreement in ${family.id}`);
  }
}
if (componentObservations) {
  if (!componentObservations[0]?.total) blockers.push("no original single-file component WIT fixture census");
  for (const { label, agreed, total, missing } of componentObservations) {
    console.log(`Completion-target original single-file ${label} comparisons · ${agreed}/${total} with saved agreement`);
    if (missing.length) {
      blockers.push(`${missing.length} original single-file ${label} comparisons without exact ready evidence`);
    }
  }
}
if (workspaceObservations) {
  if (!workspaceObservations[0]?.total) blockers.push("no original compiled workspace entry census");
  for (const { label, agreed, total, missing } of workspaceObservations) {
    console.log(`Completion-target original workspace ${label} comparisons · ${agreed}/${total} entries with saved agreement`);
    if (missing.length) blockers.push(`${missing.length} original workspace ${label} comparisons without exact ready evidence`);
  }
}
if (outputContexts) {
  const { total, agreed, completionTarget, missing } = outputContexts;
  if (!total) blockers.push("no original returning embedded test census");
  console.log(`Original embedded UTXO output contexts · ${agreed}/${total} with saved agreement · ${completionTarget} in the completion-target output batch`);
  if (missing.length) blockers.push(`${missing.length} original embedded output contexts without exact ready evidence`);
}
if (declaredStorage) {
  const { total, agreed, registered } = declaredStorage;
  console.log(`Completion-target original declared UTXO storage · ${agreed}/${total} with saved agreement`);
  if (agreed !== total || registered !== total) {
    blockers.push(`original declared UTXO storage census has ${registered} registrations and ${agreed} exact agreements for ${total} exports`);
  }
}
if (writtenTypeOrigins) {
  const { total, agreed, missing } = writtenTypeOrigins;
  console.log(`Completion-target original written type origins · ${agreed}/${total} with saved agreement`);
  if (!total) blockers.push("no original written type origin census");
  if (missing.length) blockers.push(`${missing.length} original written type origin comparisons without exact ready evidence`);
}
if (blockers.length) {
  console.log(`Inventory completion check remains open (${blockers.join(", ")})`);
  if (values["require-complete"]) {
    for (const id of unclassifiedAddedSelectors) console.log(`  Unclassified completion-target native selector · ${id}`);
    for (const id of extraClassifications) console.log(`  Completion classification without an added selector · ${id}`);
    for (const id of removedSelectors) console.log(`  Removed native selector · ${id}`);
    for (const { id, previous, completion } of changedSelectorOutcomes) {
      console.log(`  Changed native selector outcome · ${id} · ${previous} → ${completion}`);
    }
    for (const id of bitwise.missing) console.log(`  Open bitwise assertion · ${id}`);
    for (const [label, { missing }] of originalCohorts) {
      for (const id of missing) console.log(`  Open ${label} comparison · ${id}`);
    }
    for (const { selector, missing } of originalParser.pendingLayout) {
      console.log(`  Open parser layout assertion · ${selector} · ${missing}`);
    }
    for (const { id, reason } of earlierCohorts.pending) {
      console.log(`  Open completion reconciliation · ${id} · ${reason}`);
    }
    for (const { label, missing } of componentObservations ?? []) {
      for (const fixture of missing) console.log(`  Open single-file ${label} comparison · ${fixture}`);
    }
    for (const { label, missing } of workspaceObservations ?? []) {
      for (const program of missing) console.log(`  Open workspace ${label} comparison · ${program}`);
    }
    for (const program of outputContexts?.missing ?? []) console.log(`  Open embedded output context · ${program}`);
    for (const id of openObligations) console.log(`  Open obligation · ${id}`);
    for (const { owner, selector, disposition, nativeReceipt } of unverifiedChangedTests) {
      const native = nativeReceipt === "ci-registered" ? " · native CI registered, receipt pending" : "";
      console.log(`  Open target selector · ${selector} · ${owner} · ${disposition}${native}`);
    }
    for (const { suite, selector, disposition } of upstreamPresence?.openSelectors ?? []) {
      const reason = disposition ? ` · ${disposition.reason}` : "";
      console.log(`  Open original selector · ${suite}::${selector}${reason}`);
    }
    for (const { source, selector, status } of pendingNativeRelease) {
      const detail = status === "ci-registered" ? "CI registered" : "no matching release receipt";
      console.log(`  Open native release assertion · ${source}::${selector} · ${detail}`);
    }
    for (const { corpus, reason } of upstreamPresence?.savedEvidenceIssues ?? []) {
      console.log(`  Upstream evidence issue · ${corpus} · ${reason}`);
    }
    process.exitCode = 1;
  }
} else {
  console.log("Inventory completion check passed. The package gates and aggregate audit require separate verification.");
}
if (recordedDefects.length) {
  console.log(`${recordedDefects.length} native defect dispositions require verification by the upstream assertion audit`);
}
if (pairedDefects.size) {
  console.log(`${pairedDefects.size} paired native defect dispositions verified from saved KINK locks`);
  for (const id of pairedDefects) console.log(`  ${id}`);
}
for (const { id, evidence } of shadowDefects) {
  console.log(`  ${id} · ${evidence.length} independent native and guest snapshot pairs verified`);
}
const currentCases = new Set(currentExecution.filter(({ view }) => view === "execution").map(({ program }) => program));
const missing = historicalCases.difference(currentCases);
console.log(`Historical execution case IDs with a matching current execution comparison: ${historicalCases.size - missing.size}/${historicalCases.size}`);
if (values["missing-historical"]) {
  console.log("Historical case IDs without a matching current execution comparison:");
  for (const id of [...missing].sort()) console.log(`  ${id}`);
}

for (const [phase, counts] of totals) {
  const applicable = [...counts.values()].reduce((sum, count) => sum + count, 0) - (counts.get("excluded") ?? 0);
  const remaining = statuses.filter((status) => status !== "verified" && counts.has(status))
    .map((status) => `${counts.get(status)} ${status}`).join(", ");
  const previous = uncoveredWithHistory.get(phase);
  const history = previous ? ` (${previous} uncovered with historical evidence)` : "";
  console.log(`${phase.padEnd(18)} ${counts.get("verified") ?? 0}/${applicable} verified  ${remaining}${history}`.trimEnd());
}
