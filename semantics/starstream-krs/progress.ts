import { stat, mkdir, readdir, rename } from "node:fs/promises";
import { basename, dirname, join, relative, resolve, sep } from "node:path";
import { parse } from "smol-toml";
import { verifyPairedNativeDefects, type PairedNativeDefect } from "./kink-evidence.ts";
import { auditUpstreamPresence } from "./upstream-presence.ts";
import {
  auditDeclaredUtxoStorage, auditEmbeddedOutputContexts, auditSingleFileComponentObservations,
  auditWorkspaceComponentObservations, auditWrittenTypeOrigins,
} from "./upstream-artifact-presence.ts";
import { auditMainReferenceEvidence, type CompletionTarget } from "./main-reference-evidence.ts";
import { verifyBooleanTupleLetElseShadowDisposition, verifyRecordLetElseShadowDisposition } from "./let-else-shadow-evidence.ts";

type PackageState = {
  id: string; directory?: string; state: string; focus: string; assignment?: string;
  shared_corpora?: string[]; parked_corpora?: string[];
};
type Handoff = {
  artifact: string; from: string; to: string; state: "working" | "waiting" | "verified";
  detail: string; evidence?: string;
};
type SharedAssignment = { name: string; state: "working" | "waiting" | "verified"; focus: string };
type Decision = { id: string; title: string; question: string; evidence: string; resolution?: string };
type Batch = {
  id: string; title: string; state: "working" | "waiting" | "on hold" | "verified";
  owner?: string; needs?: string[]; decisions?: string[]; output: string;
};
type VerificationState = { id: string; state: "working" | "waiting" | "verified"; focus: string; evidence?: string };
type RevisionStatus = { starstream: string; state: string; focus: string };
type NativeBaseline = { main_merge?: RevisionStatus; branch_update?: RevisionStatus; wasm_upstream_preview?: RevisionStatus };
type Progress = {
  package: PackageState[]; verification: VerificationState[]; handoff?: Handoff[]; shared_assignment?: SharedAssignment;
  batch?: Batch[]; decision?: Decision[];
};
type PackageGate = { id: string; directory: string; checks: string[] };
type Roadmap = {
  completion_target: CompletionTarget;
  reference_target: { starstream: string; k_rust: string };
  verification_gate: { id: string; title: string; done_when: string }[];
  package_gate: PackageGate[];
};
type Inventory = {
  baseline: { starstream: string; k_rust: string };
  corpora: Record<string, string>;
  obligation: {
    id: string; phase: string; status: string; expected: string; note?: string;
    reference_revision?: string;
    native_defect?: unknown; paired_native_defect?: PairedNativeDefect;
  }[];
};
type Verdict = { program: string; view: string; implementation: string; required: boolean; verdict: string; reason?: string; outcome?: string; failure?: string };
type Peer = { program: string; check: string; verdict: string; reason?: string };
type Query = { id: string; status: string; witness?: string };
type Mutation = { id: string; status: string; killer?: string; reason?: string };
type Expectation = { id: string; expectation: string };
type Flow = {
  name?: string; check?: { name: string; required?: boolean }[];
  patterns?: { files?: string; krs?: string }[];
};
type PatternDeclaration = { id: string; programs?: string[] };
type MutationDeclaration = { id: string; expect?: string };
type CheckDeclarations = {
  patterns: PatternDeclaration[]; mutations: MutationDeclaration[]; unavailable: string[];
};
type Lock = {
  compare?: { verdict?: Verdict[]; check?: Peer[] };
  query?: { pattern?: Query[] };
  run?: { mutation?: Mutation[]; program?: Expectation[] };
};
type Corpus = {
  html: string; locked: boolean; views: Verdict[]; checks: Peer[]; queries: Query[];
  mutations: Mutation[]; expectations: Expectation[];
  declared: CheckDeclarations;
};
type Metric = { label: string; count: number; total: number };
type Run = {
  id: string; owner: string; corpus: string; command: string[];
  started: string; finished?: string; exit?: number | null; pid?: number; cwd?: string;
  interruption?: string;
  kinkExit?: number; incompleteChecks?: number; observerFailures?: number; inconclusiveExpectations?: number;
};
type CoverageReport = {
  schema: string;
  spec?: { files?: { name: string; sha256: string }[] };
  settings: { tiers: number[] };
  summary: { covered: number; open: number; waived: number };
};

const workspace = import.meta.dir;
const docs = join(workspace, "docs");
const output = join(docs, "progress.html");
const runsDirectory = join(docs, ".progress-runs");

async function readToml<T>(path: string): Promise<T> {
  return parse(await Bun.file(path).text(), { integersAsBigInt: "asNeeded" }) as T;
}

async function loadPackages() {
  const [roadmap, progress] = await Promise.all([
    readToml<Roadmap>(join(docs, "semantics-roadmap.toml")),
    readToml<Progress>(join(docs, "progress.toml")),
  ]);
  const gates = new Map(roadmap.package_gate.map((gate) => [gate.id, gate]));
  const seen = new Set<string>();
  const packages = progress.package.map((status) => {
    const gate = gates.get(status.id);
    if (seen.has(status.id) || (!gate && status.state !== "parked") ||
        (gate && !["working", "queued", "on hold", "verified"].includes(status.state))) {
      throw new Error(`Invalid work state for ${status.id}`);
    }
    seen.add(status.id);
    const directory = gate?.directory ?? status.directory;
    if (!directory) throw new Error(`Missing directory for ${status.id}`);
    return { ...status, directory, inScope: gate !== undefined, checks: gate?.checks ?? [] };
  });
  for (const id of gates.keys()) if (!seen.has(id)) throw new Error(`Set a work state for ${id}`);
  const handoffs = progress.handoff ?? [];
  for (const { from, to, artifact } of handoffs) {
    if (!gates.has(from) || !gates.has(to)) throw new Error(`Unknown in-scope package in handoff for ${artifact}`);
  }
  const batches = progress.batch ?? [];
  const decisions = new Map<string, Decision>();
  for (const decision of progress.decision ?? []) {
    if (decisions.has(decision.id)) throw new Error(`Duplicate decision ${decision.id}`);
    decisions.set(decision.id, decision);
  }
  const batchTitles = new Map<string, string>();
  for (const { id, title, needs, state, owner, decisions: requiredDecisions } of batches) {
    if (batchTitles.has(id) || needs?.some((dependency) => !batchTitles.has(dependency))) {
      throw new Error(`List each prerequisite before work batch ${id}`);
    }
    if (!["working", "waiting", "on hold", "verified"].includes(state) || (state === "working" && !owner)) {
      throw new Error(`Set a work state and owner for batch ${id}`);
    }
    for (const decision of requiredDecisions ?? []) {
      if (!decisions.has(decision)) throw new Error(`Unknown decision ${decision} for work batch ${id}`);
    }
    batchTitles.set(id, title);
  }
  const verificationStates = new Map(progress.verification.map((state) => [state.id, state]));
  if (verificationStates.size !== progress.verification.length || verificationStates.size !== roadmap.verification_gate.length) {
    throw new Error("Expected one progress state per verification gate");
  }
  const verification = roadmap.verification_gate.map((gate) => {
    const state = verificationStates.get(gate.id);
    if (!state || !["working", "waiting", "verified"].includes(state.state)) {
      throw new Error(`Invalid verification state for ${gate.id}`);
    }
    return { ...gate, ...state };
  });
  return { roadmap, packages, handoffs, batches, batchTitles, decisions, verification, sharedAssignment: progress.shared_assignment };
}

function escape(value: unknown) {
  const label = value !== null && typeof value === "object"
    ? JSON.stringify(value, (_key, item) => typeof item === "bigint" ? item.toString() : item)
    : String(value ?? "");
  return label.replace(/[&<>"']/g, (character) => ({
    "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;",
  })[character]!);
}

function link(path: string, label: string) {
  const href = relative(docs, path).split(sep).map(encodeURIComponent).join("/");
  return `<a href="${href}">${escape(label)}</a>`;
}

function stateBadge(state: string) {
  return `<span class="state" data-state="${escape(state)}">${escape(state)}</span>`;
}

function verdictMetrics(
  views: Verdict[], checks: Peer[], queries: Query[], mutations: Mutation[], expectations: Expectation[],
): Metric[] {
  return [
    { label: "Required views equal", count: views.filter(({ verdict, outcome }) => verdict === "equal" && outcome !== "failed").length, total: views.length },
    { label: "Required peer checks hold", count: checks.filter(({ verdict }) => verdict === "holds").length, total: checks.length },
    { label: "Query witnesses hit", count: queries.filter(({ status }) => status === "hit").length, total: queries.length },
    { label: "Saved mutations killed", count: mutations.filter(({ status }) => status === "killed").length, total: mutations.length },
    { label: "Saved expectations hold", count: expectations.filter(({ expectation }) => expectation === "holds").length, total: expectations.length },
  ];
}

function progressMeters(metrics: Metric[], empty: string) {
  const known = metrics.filter(({ total }) => total > 0);
  if (!known.length) return `<span class="quiet">${escape(empty)}</span>`;
  return `<span class="meters">${known.map(({ label, count, total }) => {
    const status = count === total ? "full" : count === 0 ? "empty" : "partial";
    const percent = count / total * 100;
    return `<span class="meter" role="img" aria-label="${count} of ${total} ${escape(label.toLowerCase())}">
      <span class="meter-ring" data-fill="${status}" style="--fill:${percent}%" aria-hidden="true"><span>${count}/${total}</span></span>
      <span class="meter-label" aria-hidden="true">${escape(label)}</span>
    </span>`;
  }).join("")}</span>`;
}

function evidenceTable(headers: string[], rows: unknown[][]) {
  return `<div class="table-wrap"><table><thead><tr>${headers.map((name) => `<th scope="col">${escape(name)}</th>`).join("")}</tr></thead>
  <tbody>${rows.map((cells) => `<tr>${cells.map((cell) => `<td>${escape(cell)}</td>`).join("")}</tr>`).join("")}</tbody></table></div>`;
}

async function corpusList(directory: string, shared: string[] = []) {
  const root = resolve(workspace, directory);
  const paths = new Set(shared.map((path) => resolve(workspace, path)));
  const glob = new Bun.Glob("{kink,diagnostics-kink,acceptance-kink}/**/FLOW.toml");
  for await (const path of glob.scan({ cwd: root })) paths.add(dirname(join(root, path)));
  return [...paths].sort();
}

async function updateArchitectureCorpusIndex(groups: { name: string; directory: string; corpora: string[] }[]) {
  const architecture = join(docs, "architecture.html");
  const file = Bun.file(architecture);
  if (!(await file.exists())) return;
  const html = await file.text();
  const start = "<!-- kink-corpus-index:start -->";
  const end = "<!-- kink-corpus-index:end -->";
  const first = html.indexOf(start);
  const last = html.indexOf(end);
  if (first === -1 || last < first) return;
  const wasmGroups = await Promise.all(["wasm-krs", "starstream-wasm-extensions-krs"].map(async (name) => {
    const directory = `../${name}`;
    return { name, directory, corpora: await corpusList(directory) };
  }));
  const entries = [...groups, ...wasmGroups];
  const total = entries.reduce((sum, { corpora }) => sum + corpora.length, 0);
  const index = `<p><strong>${total} KINK manifests</strong> across ${entries.length} packages. Open a package to find its flows. <a href="progress.html">Saved comparison and coverage reports</a></p>\n` +
    entries.map(({ name, directory, corpora }) => {
      const root = resolve(workspace, directory);
      return `<details><summary><code>${escape(name)}</code> · ${corpora.length} ${corpora.length === 1 ? "manifest" : "manifests"}</summary><ul>${
        corpora.map(corpus => `<li>${link(join(corpus, "FLOW.toml"), relative(root, corpus))}</li>`).join("")
      }</ul></details>`;
    }).join("\n");
  const updated = html.slice(0, first + start.length) + `\n${index}\n` + html.slice(last);
  if (updated !== html) await atomicWrite(architecture, updated);
}

async function coverageEvidence(directory: string, receipt: CoverageReport) {
  const expected = receipt.spec?.files?.find(({ name }) => name === "definition.k")?.sha256;
  const emission = Bun.file(join(directory, "definition.k"));
  if (!expected || !(await emission.exists())) return "emission unavailable";
  const bytes = await emission.arrayBuffer();
  const hash = new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
  return hash === expected ? "matches emitted K" : "older emission";
}

async function checkDeclarations(directory: string, flow: Flow): Promise<CheckDeclarations> {
  const patternFiles = new Set<string>();
  const unavailable: string[] = [];
  for (const source of flow.patterns ?? []) {
    if (source.krs) unavailable.push(source.krs);
    if (!source.files) continue;
    const files = await Array.fromAsync(new Bun.Glob(source.files).scan({ cwd: directory, onlyFiles: true }));
    if (!files.length) unavailable.push(source.files);
    for (const file of files) patternFiles.add(file);
  }
  if (!flow.patterns?.length && await Bun.file(join(directory, "PATTERNS.toml")).exists()) {
    patternFiles.add("PATTERNS.toml");
  }
  const mutationDir = join(directory, "mutations");
  const topics = await readdir(mutationDir).catch((error: NodeJS.ErrnoException) => {
    if (error.code !== "ENOENT") throw error;
    return undefined;
  });
  const lists = topics?.filter((topic) => topic.endsWith(".toml")).sort().map((topic) => ({
    path: join(mutationDir, topic), prefix: `${basename(topic, ".toml")}/`,
  })) ?? (await Bun.file(join(directory, "MUTATIONS.toml")).exists()
    ? [{ path: join(directory, "MUTATIONS.toml"), prefix: "" }]
    : []);
  const [patterns, mutations] = await Promise.all([
    Promise.all([...patternFiles].map(async (file) =>
      (await readToml<{ pattern?: PatternDeclaration[] }>(join(directory, file))).pattern ?? [])),
    Promise.all(lists.map(async ({ path, prefix }) =>
      ((await readToml<{ mutation?: MutationDeclaration[] }>(path)).mutation ?? [])
        .map(({ id, expect }) => ({ id: `${prefix}${id}`, expect })))),
  ]);
  return { patterns: patterns.flat(), mutations: mutations.flat(), unavailable };
}

function declaredMetrics(declared: CheckDeclarations, queries: Query[], mutations: Mutation[]): Metric[] {
  const savedQueries = new Map(queries.map((row) => [row.id, row.status]));
  const savedMutations = new Map(mutations.map((row) => [row.id, row.status]));
  return [
    { label: "Declared patterns with a saved verdict", count: declared.patterns.filter(({ id }) => savedQueries.has(id)).length,
      total: declared.patterns.length },
    { label: "Declared mutations with a saved verdict", count: declared.mutations.filter(({ id }) => savedMutations.has(id)).length,
      total: declared.mutations.length },
  ];
}

async function renderCorpus(directory: string, coverageRun?: Run): Promise<Corpus> {
  const flowPath = join(directory, "FLOW.toml");
  const lockPath = join(directory, "kink.lock");
  const name = relative(workspace, directory);
  const flow = await readToml<Flow>(flowPath);
  const declared = await checkDeclarations(directory, flow);
  const hasDeclarations = declared.patterns.length > 0 || declared.mutations.length > 0;
  const unavailable = declared.unavailable.length
    ? `<p>Pattern declarations unavailable to this report · ${escape(declared.unavailable.join(", "))}</p>` : "";
  let coverage = "";
  if (coverageRun) {
    const path = join(runsDirectory, `${coverageRun.id}.report.json`);
    const receipt = await Bun.file(path).json().catch(() => undefined) as CoverageReport | undefined;
    if (receipt?.schema === "kink-flow-coverage") {
      const { covered, open, waived } = receipt.summary;
      const evidence = await coverageEvidence(directory, receipt);
      const metrics = [{ label: "Recorded coverage obligations covered", count: covered, total: covered + open }];
      coverage = `<p>Recorded tier ${escape(receipt.settings.tiers.join(", "))} coverage ·
        ${open} open · ${waived} waived · ${stateBadge(evidence)} · ${link(path, "Run report")}</p>
        ${progressMeters(metrics, "No unwaived coverage obligations")}`;
    }
  }
  const lockFile = Bun.file(lockPath);
  if (!(await lockFile.exists())) return {
    html: `<li>${link(flowPath, name)} <span class="quiet">No verdict lock</span>
      ${hasDeclarations ? progressMeters(declaredMetrics(declared, [], []), "") : ""}${unavailable}${coverage}</li>`,
    locked: false, views: [], checks: [], queries: [], mutations: [], expectations: [],
    declared,
  };
  const [lock, info] = await Promise.all([readToml<Lock>(lockPath), stat(lockPath)]);
  const verdicts = lock.compare?.verdict ?? [];
  const peers = lock.compare?.check ?? [];
  const queries = lock.query?.pattern ?? [];
  const mutations = lock.run?.mutation ?? [];
  const expectations = lock.run?.program ?? [];
  const optional = new Set(flow.check?.filter(({ required }) => required === false).map(({ name }) => name));
  const required = verdicts.filter((row) => row.required);
  const requiredPeers = peers.filter((row) => !optional.has(row.check));
  const metrics = verdictMetrics(required, requiredPeers, queries, mutations, expectations);
  const declaredPatterns = new Map(declared.patterns.map((row) => [row.id, row]));
  const declaredMutations = new Map(declared.mutations.map((row) => [row.id, row]));
  const queryRows = new Map(queries.map((row) => [row.id, row]));
  const mutationRows = new Map(mutations.map((row) => [row.id, row]));
  const html = `<li><details>
    <summary><strong>${escape(name)}</strong>
      <span class="corpus-meters">${progressMeters(metrics, "No saved verdicts")}</span>
    </summary>
    <p>${link(flowPath, "Case manifest")} · ${link(lockPath, "Raw verdicts")} · Lock modified ${escape(info.mtime.toISOString())}</p>
    ${hasDeclarations ? progressMeters(declaredMetrics(declared, queries, mutations), "") : ""}
    ${unavailable}
    ${coverage}
    ${peers.length ? evidenceTable(["Program", "Peer check", "Use", "Verdict", "Reason"], peers.map((row) =>
      [row.program, row.check, optional.has(row.check) ? "Report only" : "Required", row.verdict, row.reason])) : ""}
    ${verdicts.length ? evidenceTable(["Program", "Implementation", "View", "Use", "Verdict", "Reason"], verdicts.map((row) =>
      [row.program, row.implementation, row.view, row.required ? "Required" : "Report only",
        row.outcome === "failed" ? "Observer failed" : row.verdict, row.reason ?? row.failure])) : ""}
    ${queryRows.size || declaredPatterns.size ? evidenceTable(["Pattern", "Saved status", "Witness program", "Claimed programs"],
      [...new Set([...declaredPatterns.keys(), ...queryRows.keys()])].map((id) => {
        const row = queryRows.get(id);
        return [id, row?.status ?? "No saved verdict", row?.witness, declaredPatterns.get(id)?.programs?.join(", ")];
      })) : ""}
    ${mutationRows.size || declaredMutations.size ? evidenceTable(["Mutation", "Expected", "Saved status", "Killer", "Reason"],
      [...new Set([...declaredMutations.keys(), ...mutationRows.keys()])].map((id) => {
        const declaration = declaredMutations.get(id);
        const row = mutationRows.get(id);
        return [id, declaration ? declaration.expect ?? "kill" : "", row?.status ?? "No saved verdict", row?.killer, row?.reason];
      })) : ""}
    ${expectations.length ? evidenceTable(["Program", "Saved baseline expectation"], expectations.map((row) =>
      [row.id, row.expectation])) : ""}
  </details></li>`;
  return { html, locked: true, views: required, checks: requiredPeers, queries, mutations, expectations, declared };
}

async function readRuns() {
  const names = await readdir(runsDirectory).catch((error: NodeJS.ErrnoException) => {
    if (error.code !== "ENOENT") throw error;
    return [];
  });
  const runs = await Promise.all(names.filter((name) => name.endsWith(".json") && !name.endsWith(".report.json"))
    .map((name) => Bun.file(join(runsDirectory, name)).json() as Promise<Run>));
  return runs.sort((a, b) => b.started.localeCompare(a.started));
}

function runStatus(run: Run) {
  if (run.observerFailures) {
    return `${run.observerFailures} required observer ${run.observerFailures === 1 ? "failure" : "failures"} (KINK exit ${run.kinkExit})`;
  }
  if (run.incompleteChecks) {
    const count = run.incompleteChecks;
    return `${count} required ${count === 1 ? "check is" : "checks are"} inconclusive (KINK exit ${run.kinkExit})`;
  }
  if (run.inconclusiveExpectations) {
    const count = run.inconclusiveExpectations;
    return `${count} baseline ${count === 1 ? "expectation is" : "expectations are"} inconclusive (KINK exit ${run.kinkExit})`;
  }
  if (run.finished) return run.exit === 0 ? "Exit 0" : run.exit === null
    ? run.interruption ? `Interrupted (${run.interruption})` : "Interrupted"
    : `Exit ${run.exit}`;
  try {
    if (run.pid !== undefined && process.kill(run.pid, 0)) return "Running";
  } catch (error) {
    // The process is visible across tool sandboxes even when signaling is denied.
    if ((error as NodeJS.ErrnoException).code === "EPERM") return "Running";
  }
  return "No live process recorded";
}

async function atomicWrite(path: string, value: string) {
  const temp = `${path}.${crypto.randomUUID()}.tmp`;
  await Bun.write(temp, value);
  await rename(temp, path);
}

async function render() {
  const [{ roadmap, packages, handoffs, batches, batchTitles, decisions, verification, sharedAssignment }, runs, inventory, presenceAudit, nativeBaseline] = await Promise.all([
    loadPackages(), readRuns(), readToml<Inventory>(join(docs, "parity-inventory.toml")),
    auditUpstreamPresence().then((summary) => ({ summary, error: undefined }))
      .catch((error: unknown) => ({ summary: undefined, error: String(error) })),
    readToml<NativeBaseline>(join(docs, "native-baseline.toml")),
  ]);
  const presence = presenceAudit.summary;
  const componentObservations = presence && auditSingleFileComponentObservations(presence.artifactFamilies);
  const workspaceObservations = presence && auditWorkspaceComponentObservations(presence.artifactFamilies);
  const outputContexts = presence && auditEmbeddedOutputContexts(presence.artifactFamilies);
  const declaredStorage = presence && auditDeclaredUtxoStorage(presence.artifactFamilies);
  const writtenTypeOrigins = presence && auditWrittenTypeOrigins(presence.artifactFamilies);
  const inScopeRust = presence && presence.rust.passed - presence.scope.outsideSemanticSlice;
  const rustCounts = presence?.families.reduce((total, family) => ({
    present: total.present + family.present,
    inputReady: total.inputReady + family.inputReady,
    agreed: total.agreed + family.agreed,
  }), { present: 0, inputReady: 0, agreed: 0 });
  const applicable = inventory.obligation.filter(({ status }) => status !== "excluded");
  const inventoryMetric = {
    label: "Baseline obligations marked verified",
    count: applicable.filter(({ status }) => status === "verified").length,
    total: applicable.length,
  };
  const pairedDefects = await verifyPairedNativeDefects(inventory.corpora, inventory.obligation)
    .then((ids) => ({ ids, error: undefined }))
    .catch((error: unknown) => ({ ids: new Set<string>(), error: String(error) }));
  const shadowDefects = await Promise.allSettled([
    verifyRecordLetElseShadowDisposition(inventory.obligation),
    verifyBooleanTupleLetElseShadowDisposition(inventory.obligation),
  ]);
  const verifiedDefects = new Set(pairedDefects.ids);
  for (const defect of shadowDefects) {
    if (defect.status === "fulfilled") verifiedDefects.add(defect.value.id);
  }
  const openObligations = applicable.filter(({ id, status }) => status !== "verified" && !verifiedDefects.has(id));
  const openCompilerSelectors = presence?.openSelectors.filter(({ suite }) => suite.startsWith("starstream-to-wasm/")).length;
  const nativeRelease = presence?.nativeReleaseAssertions;
  const pendingProofReceipts = nativeRelease?.filter(({ status }) => status !== "passed");
  const pendingOriginalProofs = pendingProofReceipts?.filter(({ scope }) => scope === "original").length;
  const pendingTargetProofs = pendingProofReceipts?.filter(({ scope }) => scope === "target-delta").length;
  const runStates = new Map(runs.map((run) => [run.id, runStatus(run)]));
  const activeRuns = runs.filter((run) => runStates.get(run.id) === "Running");
  const coverageRuns = new Map<string, Run>();
  for (const run of runs) {
    const corpus = resolve(workspace, run.corpus);
    if ((run.exit === 0 || run.exit === 3) && run.command[2] === "coverage" && !coverageRuns.has(corpus)) {
      coverageRuns.set(corpus, run);
    }
  }
  const assignedLanes = new Set(packages.filter(({ state }) => state === "working")
    .map(({ assignment, id }) => assignment ?? id));
  const batchStates = new Map(batches.map(({ id, state }) => [id, state]));
  const workOrder = ["working", "ready", "blocked by decision", "waiting", "on hold"];
  const openDecisions = [...decisions.values()].filter(({ resolution }) => !resolution);
  const openDecisionIds = new Set(openDecisions.map(({ id }) => id));
  const batchBlockers = new Map<string, Set<string>>();
  for (const batch of batches) {
    const blockers = new Set((batch.decisions ?? []).filter((id) => openDecisionIds.has(id)));
    for (const dependency of batch.needs ?? []) {
      for (const blocker of batchBlockers.get(dependency) ?? []) blockers.add(blocker);
    }
    if (blockers.size && batch.state === "verified") {
      throw new Error(`Verified batch ${batch.id} still depends on an open decision`);
    }
    batchBlockers.set(batch.id, blockers);
  }
  function batchWorkState({ id, state, needs = [] }: Batch) {
    if (batchBlockers.get(id)?.size) return "blocked by decision";
    return state === "waiting" && needs.every((dependency) => batchStates.get(dependency) === "verified")
      ? "ready" : state;
  }
  const batchLink = (id: string) => `<a href="#batch-${escape(id)}">${escape(batchTitles.get(id))}</a>`;
  const decisionLink = (id: string) => `<a href="#decision-${escape(id)}">${escape(decisions.get(id)?.title)}</a>`;
  const openBatches = workOrder.flatMap((state) => batches.filter((batch) => batchWorkState(batch) === state));
  const readyBatches = openBatches.filter((batch) => batchWorkState(batch) === "ready");
  const decisionRows = openDecisions.map(({ id, title, question, evidence }) => {
    const affected = batches.filter((batch) => batchBlockers.get(batch.id)?.has(id));
    const direct = affected.filter((batch) => batch.decisions?.includes(id));
    const downstream = affected.filter((batch) => !batch.decisions?.includes(id));
    return `<tr id="decision-${escape(id)}"><th scope="row">${escape(title)}</th>
      <td>${escape(question)} <a href="${escape(evidence)}">Evidence</a></td>
      <td>${direct.map((batch) => batchLink(batch.id)).join("<br>") || "—"}</td>
      <td>${downstream.map((batch) => batchLink(batch.id)).join("<br>") || "—"}</td></tr>`;
  });
  function workTable(items: Batch[]) {
    const rows = items.map((batch) => {
      const { id, title, owner, needs = [], output } = batch;
      const openPrerequisites = needs.filter((dependency) => batchStates.get(dependency) !== "verified");
      const verifiedPrerequisites = needs.filter((dependency) => batchStates.get(dependency) === "verified");
      const blockers = [...(batchBlockers.get(id) ?? [])];
      const prerequisiteLinks = openPrerequisites.length
        ? `${openPrerequisites.map(batchLink).join("<br>")}${verifiedPrerequisites.length ?
            `<details><summary>${verifiedPrerequisites.length} verified</summary>${verifiedPrerequisites.map(batchLink).join("<br>")}</details>` : ""}`
        : verifiedPrerequisites.map(batchLink).join("<br>");
      return `<tr id="batch-${escape(id)}"><th scope="row">${escape(title)}</th><td>${stateBadge(batchWorkState(batch))}</td>
        <td>${escape(owner ?? "—")}</td><td>${prerequisiteLinks || "—"}</td>
        <td>${blockers.length ? `<p class="batch-decisions">${blockers.map(decisionLink).join(" · ")}</p>` : ""}${escape(output)}</td></tr>`;
    });
    return `<div class="table-wrap"><table><thead><tr><th scope="col">Batch</th><th scope="col">State</th>
      <th scope="col">Owner</th><th scope="col">Prerequisites</th><th scope="col">Deliverable</th></tr></thead>
      <tbody>${rows.join("")}</tbody></table></div>`;
  }
  const pages = await Promise.all(packages.map(async (item) => {
    const discovered = await corpusList(item.directory, item.shared_corpora);
    const parked = new Set((item.parked_corpora ?? []).map(path => resolve(workspace, path)));
    for (const path of parked) {
      if (!discovered.includes(path)) throw new Error(`Unknown parked corpus ${relative(workspace, path)}`);
    }
    const corpora = discovered.filter(path => !parked.has(path));
    const [results, parkedResults] = await Promise.all([
      Promise.all(corpora.map(corpus => renderCorpus(corpus, coverageRuns.get(corpus)))),
      Promise.all([...parked].map(corpus => renderCorpus(corpus, coverageRuns.get(corpus)))),
    ]);
    const commands = runs.filter(({ owner }) => owner === item.id);
    const declarations = results.map((result) => declaredMetrics(result.declared, result.queries, result.mutations));
    const declaredTotals = declarations[0]?.map(({ label }, index) => ({
      label,
      count: declarations.reduce((sum, metrics) => sum + metrics[index].count, 0),
      total: declarations.reduce((sum, metrics) => sum + metrics[index].total, 0),
    })) ?? [];
    const evidence = [
      { label: "Corpora locked", count: results.filter(({ locked }) => locked).length, total: results.length },
      ...verdictMetrics(
        results.flatMap((result) => result.views), results.flatMap((result) => result.checks),
        results.flatMap((result) => result.queries), results.flatMap((result) => result.mutations),
        results.flatMap((result) => result.expectations),
      ),
      ...declaredTotals,
    ];
    const summary = `<tr><th scope="row"><a href="#${escape(item.id)}">${escape(item.id)}</a></th>
      <td>${stateBadge(item.state)}${item.assignment ? `<small class="assignment">${escape(item.assignment)}</small>` : ""}
        ${activeRuns.some(({ owner }) => owner === item.id) ? `<small class="assignment">KINK run active</small>` : ""}</td>
      <td>${escape(item.focus)}</td><td class="evidence">${progressMeters(evidence, "No KINK corpora")}</td></tr>`;
    const detail = `<section id="${escape(item.id)}"><div class="package-heading"><h2>${escape(item.id)}</h2>${stateBadge(item.state)}</div>
      ${item.checks.length ? `<details><summary>Completion gate</summary><ul>${item.checks.map((check) => `<li>${escape(check)}</li>`).join("")}</ul></details>` : ""}
      <p>${item.inScope ? "Implementation scope" : "Parked evidence"} · ${corpora.length} KINK ${corpora.length === 1 ? "corpus" : "corpora"}</p>
      ${commands.length ? `<details><summary>${commands.length} tracked ${commands.length === 1 ? "run" : "runs"} · latest ${escape(runStates.get(commands[0].id))}</summary><ul>${commands.map((run) => {
        const report = join(runsDirectory, `${run.id}.report.json`);
        return `<li>${escape(runStates.get(run.id))} · ${escape(run.corpus)} · ${escape(run.started)}
          ${run.finished ? `· finished ${escape(run.finished)} · ${link(report, "Run report")}` : ""}
          ${run.cwd && run.cwd !== workspace ? `<br>Working directory <code>${escape(run.cwd)}</code>` : ""}
          <br><code>${escape(run.command.join(" "))}</code></li>`;
      }).join("")}</ul></details>` : ""}
      <ul class="corpora">${results.map((result) => result.html).join("")}</ul>
      ${parkedResults.length ? `<details><summary>${stateBadge("parked")} · Earlier corpus evidence</summary>
        <ul class="corpora">${parkedResults.map(result => result.html).join("")}</ul></details>` : ""}</section>`;
    const packageDirectory = resolve(workspace, item.directory);
    const corpusIndex = {
      name: item.id,
      directory: item.directory,
      corpora: discovered.filter(path => path.startsWith(`${packageDirectory}${sep}`)),
    };
    return { summary, detail, corpusIndex };
  }));
  const target = roadmap.reference_target;
  const completionTarget = roadmap.completion_target;
  const { bitwise, checkedFacts, originalParser, originalEventImports, formalCommentPlacement, earlierCohorts } =
    await auditMainReferenceEvidence(target, completionTarget);
  await atomicWrite(output, `<!doctype html>
<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">
<title>Starstream semantics progress</title>
<style>
  :root { font: 16px/1.48 system-ui, sans-serif; background: #f5f7f7; color: #162528; }
  main { max-width: 1260px; margin: auto; padding: 32px clamp(16px, 4vw, 46px) 60px; }
  h1 { font-size: clamp(2rem, 5vw, 3rem); letter-spacing: -.045em; margin: .26em 0; }
  h2 { letter-spacing: -.02em; margin: 0; } a { color: #075e68; } a:hover { text-decoration-thickness: 2px; }
  p { margin: .5rem 0 1rem; } .quiet, header p { color: #465c60; }
  header { margin-bottom: 1.8rem; } section { background: white; border: 1px solid #cad8d9; border-radius: 10px; margin-top: 1rem; padding: 1.15rem; }
  .table-wrap { overflow-x: auto; } table { border-collapse: collapse; width: 100%; text-align: left; }
  th, td { border-bottom: 1px solid #d9e1e1; padding: .65rem .8rem; vertical-align: top; overflow-wrap: anywhere; }
  thead { background: #e6efef; } td, th { font-variant-numeric: tabular-nums; }
  .overview th[scope="row"] { white-space: nowrap; }
  .package-heading { display: flex; align-items: center; flex-wrap: wrap; gap: .45rem .75rem; margin-bottom: .5rem; }
  .state { display: inline-flex; align-items: center; gap: .4rem; padding: .15rem .62rem; border-radius: 999px;
    background: #edf1f3; color: #3d515b; font-size: .86rem; font-weight: 650; white-space: nowrap; }
  .state::before { content: ""; width: .42rem; height: .42rem; border-radius: 50%; background: currentColor; }
  .state[data-state="working"] { background: #dceefb; color: #075278; }
  .state[data-state="ready"] { background: #e2eff0; color: #315d64; }
  .state[data-state="blocked by decision"] { background: #fbe4e4; color: #8a3136; }
  .state:is([data-state="on hold"], [data-state="waiting"]) { background: #fff0d7; color: #754700; }
  .state[data-state="older emission"] { background: #fbe4e4; color: #8a3136; }
  .state[data-state="parked"] { background: #eee8fa; color: #563781; }
  .state[data-state="verified"] { background: #dff3e2; color: #1b622e; }
  .assignment { display: block; color: #465c60; margin-top: .28rem; }
  .work-table { margin-top: .75rem; }
  .batch-decisions { margin: 0 0 .35rem; font-size: .9rem; }
  .evidence { width: 39%; min-width: 12.5rem; }
  .meters { display: flex; flex-wrap: wrap; gap: .55rem 1rem; }
  .meter { display: inline-flex; align-items: center; gap: .48rem; }
  .evidence .meter { flex: 1 1 10rem; }
  .meter-ring { --ink: #a65600; --track: #f4e5d4; --center: #fff9f0;
    box-sizing: border-box; display: grid; place-items: center; flex: none; width: 4.4rem; aspect-ratio: 1;
    padding: .24rem; border-radius: 50%; color: var(--ink); background: conic-gradient(var(--ink) var(--fill), var(--track) 0);
    font-size: .72rem; font-weight: 750; font-variant-numeric: tabular-nums; white-space: nowrap; }
  .meter-ring[data-fill="full"] { --ink: #1b703e; --center: #ebf7ee; }
  .meter-ring[data-fill="empty"] { --ink: #983237; --track: #edcbd0; --center: #fff2f3; }
  .meter-ring > span { display: grid; place-items: center; width: 100%; height: 100%; border-radius: inherit; background: var(--center); }
  .meter-label { color: #30474b; font-size: .85rem; line-height: 1.25; }
  .corpus-meters { display: block; margin: .45rem 0 .25rem 1rem; }
  .corpora { list-style: none; margin: 0; padding: 0; } .corpora > li { border-top: 1px solid #d9e1e1; padding: .6rem .1rem; }
  summary { cursor: pointer; overflow-wrap: anywhere; }
  details .table-wrap { max-height: 28rem; margin-bottom: .75rem; } code { overflow-wrap: anywhere; }
  .completion-graph { display: grid; align-items: center; gap: .55rem;
    grid-template-columns: minmax(0, 1fr) auto minmax(0, 2.35fr) auto minmax(0, 1.25fr) auto minmax(0, 1fr); }
  .completion-step { background: #f3f8f8; border: 1px solid #cad8d9; border-radius: 8px; padding: .72rem .8rem; }
  .completion-step[data-kind="external"] { background: #fff8e8; border-color: #e3c48c; }
  .completion-step[data-kind="gate"] { background: #ebf5ee; border-color: #afcebb; }
  .completion-graph h3, .completion-graph h4 { font-size: 1rem; line-height: 1.3; margin: 0; }
  .completion-graph p { font-size: .9rem; margin: .35rem 0 0; }
  .completion-lanes { display: grid; gap: .48rem; }
  .completion-arrow { color: #466266; font-size: 1.4rem; font-weight: 700; text-align: center; }
  .completion-method { margin: 1.1rem 0 .2rem; }
  .completion-method dt { font-weight: 650; }
  .completion-method dd { margin: .2rem 0 .75rem; }
  @media (max-width: 950px) {
    .completion-graph { grid-template-columns: 1fr; gap: .36rem; }
    .completion-arrow { rotate: 90deg; }
  }
</style></head><body><main>
<header><a href="#work-order">Current work order</a> · <a href="#completion">Path to 100%</a> · <a href="architecture.html#review">Current architecture and gaps</a> · <a href="architecture.html#adapter-boundary">Rules, adapters and native references</a> · <a href="progress.toml">Work assignments</a>
<h1>Starstream semantics progress</h1>
<p>Completion target Starstream <code>${escape(completionTarget.starstream.slice(0, 12))}</code> · k-rust <code>${escape(completionTarget.k_rust.slice(0, 12))}</code><br>
Previous reference audit Starstream <code>${escape(target.starstream.slice(0, 12))}</code> · k-rust <code>${escape(target.k_rust.slice(0, 12))}</code><br>
<a href="parity-inventory.toml">Inventory</a> evidence baseline <code>${escape(inventory.baseline.starstream.slice(0, 12))}</code> · Report generated ${new Date().toISOString()}</p>
${nativeBaseline.main_merge ? `<p>Merged main <code>${escape(nativeBaseline.main_merge.starstream.slice(0, 12))}</code> ${stateBadge(nativeBaseline.main_merge.state)}<br>${escape(nativeBaseline.main_merge.focus)} <a href="native-baseline.toml">Revision audit</a></p>` : ""}
${nativeBaseline.branch_update ? `<p>Earlier native revision check <code>${escape(nativeBaseline.branch_update.starstream.slice(0, 12))}</code> ${stateBadge(nativeBaseline.branch_update.state)}<br>${escape(nativeBaseline.branch_update.focus)} <a href="native-baseline.toml">Revision audit</a></p>` : ""}
${nativeBaseline.wasm_upstream_preview ? `<p>Upstream Wasm preview <code>${escape(nativeBaseline.wasm_upstream_preview.starstream.slice(0, 12))}</code> ${stateBadge(nativeBaseline.wasm_upstream_preview.state)}<br>${escape(nativeBaseline.wasm_upstream_preview.focus)} <a href="native-baseline.toml">Preview evidence</a></p>` : ""}
${progressMeters([inventoryMetric], "No applicable baseline obligations")}
<p><strong>${assignedLanes.size} assigned package ${assignedLanes.size === 1 ? "lane" : "lanes"}</strong> · ${activeRuns.length} active tracked KINK ${activeRuns.length === 1 ? "run" : "runs"} at generation</p>
${sharedAssignment ? `<p><strong>Shared assignment</strong> · ${escape(sharedAssignment.name)} ${stateBadge(sharedAssignment.state)}<br>${escape(sharedAssignment.focus)}</p>` : ""}
<p>Each ring shows saved evidence within its stated denominator. The same source can have separate parser, checker, guest and native observations. The cohort tables below distinguish canonical stage comparisons, compatibility flows and native-only evidence. Coverage badges compare a receipt to the emitted K. The architecture page identifies the current owner and remaining work for each boundary.</p></header>
${batches.length ? `<section id="work-order" aria-labelledby="work-order-heading">
<h2 id="work-order-heading">Current work order</h2>
<p>${workOrder.map((state) => `${openBatches.filter((batch) => batchWorkState(batch) === state).length} ${state}`).join(" · ")}. Ready batches have all their declared prerequisites. Assignments are recorded in <a href="progress.toml">progress.toml</a>. The run log shows KINK commands tracked in this workspace when the page was generated.</p>
${readyBatches.length ? `<p><strong>Ready to start</strong><br>${readyBatches.map(({ id }) => batchLink(id)).join(" · ")}</p>` : ""}
${decisionRows.length ? `<h3 id="decision-blockers">Decisions blocking work</h3>
<div class="table-wrap"><table><thead><tr><th scope="col">Decision</th><th scope="col">Open question</th>
  <th scope="col">Directly blocked</th><th scope="col">Blocked downstream</th></tr></thead>
<tbody>${decisionRows.join("")}</tbody></table></div>` : ""}
<div class="work-table">${workTable(openBatches)}</div>
<details><summary>Verified batches and handoffs</summary>
${workTable(batches.filter(({ state }) => state === "verified"))}
</details></section>` : ""}
<section id="completion" aria-labelledby="completion-heading">
<h2 id="completion-heading">Path to 100% at the parity target</h2>
${bitwise.total ? `<p><strong>${bitwise.agreed}/${bitwise.total} original bitwise assertions with saved agreement</strong> at the completion target. <a href="main-reference-delta.toml">Assertion and KINK program inventory</a></p>` : ""}
<p><strong>${checkedFacts.agreed}/${checkedFacts.total} completion-target checked source comparisons with saved agreement</strong> for the original bitwise bodies and historical integer controls. <a href="../typecheck/kink/upstream/checked-facts/completion-target/SOURCES.toml">Source inventory</a></p>
<p><strong>${originalParser.admission.agreed}/${originalParser.admission.total} original parser admission comparisons</strong> and <strong>${originalParser.ast.agreed}/${originalParser.ast.total} normalized AST comparisons</strong> agree at the completion target. <a href="../syntax/kink/upstream/completion-target/SOURCES.toml">Parser source inventory</a></p>
<p>The frozen compiler independently passed <strong>${originalParser.nativeAssertions} original parser selectors</strong>, including ${originalParser.debugSnapshots} exact debug snapshots. <a href="../syntax/kink/upstream/completion-target/README.md">Original parser assertion audit</a></p>
<p><strong>${formalCommentPlacement.witnessedRefusals} formal-comment refusals</strong> have paired independent KRS AST witnesses, and <strong>${formalCommentPlacement.controls.agreed}/${formalCommentPlacement.controls.total} comment-erased AST controls</strong> agree at the completion target. <a href="../syntax/kink/formal-lists/comment-placement/completion-target.toml">Formal-comment completion receipt</a></p>
${originalParser.pendingLayout.length ? `<p><strong>${originalParser.pendingLayout.length} original parser layout assertions await independent evidence.</strong> <a href="krs-typed-source-origins.md#scanner-layout-occurrences">Scanner layout evidence and dependency</a></p>` : ""}
<p><strong>${originalEventImports.agreed}/${originalEventImports.total} original single-file event interface comparisons</strong> agree at the completion target. <a href="../typed-ast/kink/event-interface/original-inputs-completion-target/README.md">Event interface projection</a></p>
${writtenTypeOrigins ? `<p><strong>${writtenTypeOrigins.agreed}/${writtenTypeOrigins.total} original single-file written type origin comparisons</strong> agree at the completion target. <a href="../syntax/kink/wasm-upstream/type-annotation-origins/README.md">Written annotation ranges and padded tuple difference</a></p>` : ""}
${componentObservations?.filter(({ total }) => total > 0).map(({ label, agreed, total }) => `<p><strong>${agreed}/${total} original single-file ${escape(label)} comparisons</strong> agree at the completion target. <a href="wasm-snapshot-assertion-audit.md">Component interface scope</a></p>`).join("") ?? ""}
${workspaceObservations?.filter(({ total }) => total > 0).map(({ label, agreed, total }) => `<p><strong>${agreed}/${total} original workspace ${escape(label)} comparisons</strong> agree at the completion target. <a href="wasm-snapshot-assertion-audit.md">Workspace interface scope</a></p>`).join("") ?? ""}
${declaredStorage ? `<p><strong>${declaredStorage.agreed}/${declaredStorage.total} original local UTXO exports</strong> agree on declared storage at the completion target. <a href="../typed-ast/kink/resource-interface/original-utxo-storage-publication-completion-target/README.md">Storage comparison</a></p>` : ""}
<p>Original selector totals use the recorded census. The completion target checks its native census and scoped evidence for changed assertions. ${link(resolve(docs, completionTarget.assertion_delta), "Completion revision delta")}</p>
${earlierCohorts.pending.length ? `<details><summary>${earlierCohorts.pending.length} earlier completion-delta cohorts awaiting reconciliation</summary>
${evidenceTable(["Cohort", "Audited partial receipts", "Remaining evidence"],
  earlierCohorts.pending.map(({ id, receipts, reason }) => [id, receipts.length, reason]))}</details>` : ""}
<p>${rustCounts && inScopeRust ? `<strong>${rustCounts.present}/${inScopeRust} original Rust selectors registered</strong> and <strong>${rustCounts.agreed}/${inScopeRust} with saved agreement</strong>. ` : ""}
<strong>${inventoryMetric.count}/${applicable.length} applicable obligations marked verified</strong>, with ${verifiedDefects.size} independently witnessed native defect dispositions and ${openObligations.length} obligations still open.
Completion requires all three gates below at the same target, including each applicable assertion within an aggregate wrapper. Coverage percentages track the rules exercised by a run. The hill-climb gate accounts for remaining rules and meaningful mutants.</p>
<p>These gates establish regression evidence for the language semantics. The architecture page describes the state and observation relations a formal refinement proof would need. <a href="architecture.html#traces">Traces and refinement</a> · <a href="open-language-decisions.md">Open language decisions</a></p>
<div class="completion-graph" role="group" aria-label="Dependency graph from pin reconciliation and parallel work through integration to the final parity gate">
  <div class="completion-step">
    <h3>Target pin and assertion list</h3>
    <p>Audit every change through <code>${escape(completionTarget.starstream.slice(0, 12))}</code>. Each lane can begin with its named fixtures and record the revision used for its receipts.</p>
    <p><a href="native-baseline.toml">Revision evidence</a></p>
  </div>
  <div class="completion-arrow" aria-hidden="true">→</div>
  <div class="completion-lanes">
    <h3>Parallel work at the frozen target</h3>
    <div class="completion-step">
      <h4>Semantics work that can proceed now</h4>
      <ol>
        <li>Verify how solved source payloads and closed conditional branches reach pattern coverage.</li>
        <li>Join and replay the general structural enum columns alongside the prelude and missing-record-origin controls.</li>
        <li>Refresh the shared record-matrix campaign across source and typed WIT inputs. Account for each remaining coverage row or meaningful mutant before closing the independent checkpoint.</li>
      </ol>
      <p><a href="#batch-inferred-matrix-column-substitution">Solved column types</a> · <a href="#batch-closed-conditional-match-layout">Conditional matches</a> · <a href="#batch-fixed-structural-enum-matrix-columns">Typed enum columns</a> · <a href="#batch-nested-record-matrix-hill-climb">Pattern evidence</a> · <a href="#batch-independent-semantics-checkpoint">Independent checkpoint</a></p>
      <p>The Unicode identifier lane passed its locked three-parser admission and full AST checks. The original parser corpus has a separate replay against the joined scanner.</p>
      <p><a href="#batch-unicode-identifier-lexical-properties">Unicode identifier evidence</a></p>
    </div>
    <div class="completion-step">
      <h4>Original multifile wrapper scope</h4>
      <p>The scope audit checks the source graph, checker, logical interfaces and guest receipts for the original workspaces. Raw Rust graph presentation, rendered diagnostic text and serialized WIT retain the frozen native wrapper receipt.</p>
      <p><a href="#batch-original-multifile-wrapper-scope">Scope and prerequisites</a></p>
    </div>
    <div class="completion-step" data-kind="external">
      <h4>Native release proof runner</h4>
      <p>Release proof execution is on hold. The inactive workflow example records how to collect satisfiability and tamper outcomes${pendingOriginalProofs === undefined ? "" : ` for ${pendingOriginalProofs} original selectors`}${pendingTargetProofs === undefined ? "" : ` and ${pendingTargetProofs} target-delta selectors`}.</p>
      <p><a href="proof-assertion-audit.md">Exact selectors and commands</a></p>
    </div>
    <div class="completion-step" data-kind="external">
      <h4>KRS tooling and compiler assertions</h4>
      <p>Typed scanner layout occurrences feed the two original comment assertions and padded single-file source ranges. The strict reporter retains outstanding source and component assertions${openCompilerSelectors === undefined ? "" : ` across ${openCompilerSelectors} original wrapper selectors`}.</p>
      <p><a href="#batch-typed-scanner-layout-occurrences">Scanner dependency</a> · <a href="wasm-snapshot-assertion-audit.md">Wrapper assertions</a></p>
    </div>
    <div class="completion-step" data-kind="external">
      <h4>Language decisions and native host boundaries</h4>
      <p>Apply each language decision to its affected syntax, checker or guest cases. General host reentry and durable rollback need native execution points that expose the corresponding state.</p>
      <p><a href="#decision-blockers">Decision dependencies</a> · <a href="#batch-host-reentry-and-rollback">Host prerequisites</a></p>
    </div>
    <div class="completion-step" data-kind="external">
      <h4>Attached-token transaction replay</h4>
      <p>Establish typed callback ownership across distinct compiled token components. Full attached-token replay separately requires the missing native detach and owner-clearing transitions before the projected trace can bind to a proof statement.</p>
      <p><a href="#batch-typed-token-cross-component-dispatch">Callback ownership</a></p>
      <p><a href="../integration/kink/loaded-token-transfer/traced/README.md">Attached-token evidence</a></p>
    </div>
  </div>
  <div class="completion-arrow" aria-hidden="true">→</div>
  <div class="completion-step">
    <h3>Integrate and refresh evidence</h3>
    <p>Join the independent semantics checkpoint with target evidence from the other lanes. Reconcile the earlier census selector by selector and audit disagreements against the same frozen inputs. Refresh affected locks after their definitions join.</p>
  </div>
  <div class="completion-arrow" aria-hidden="true">→</div>
  <div class="completion-step" data-kind="gate">
    <h3>Final locked run</h3>
    <p>On the final definitions, pass the corpus, KINK hill-climb and native agreement gates. Preserve justified exclusions and paired defects in the audit.</p>
  </div>
</div>
<dl class="completion-method">
  <dt>Batch implementation after the boundary is known</dt>
  <dd>Agree on the source, typed artifact and observable outcome before fan-out. Write related rules, fixtures and mutations together, share one warm build per definition before starting timed observers, and try the mutation’s intended witness first. Batch document and inventory edits with no build.</dd>
  <dt>Prepare the external paths early</dt>
  <dd>Use the pinned Rust parser API for scoped source-label comparisons while the typed Wasm provenance interface remains open. Release proof execution is on hold. The broader typed Wasm emitter has its own milestone.</dd>
  <dt>Refresh evidence where it can change a decision</dt>
  <dd>Run each changed boundary’s focused cases at integration. Evidence from its previous definition stays provisional until refreshed. Run the complete in-scope campaign once on the final integrated definitions. Classify unreachable or equivalent rules with a reason and keep unexplained results open.</dd>
</dl>
</section>
<section aria-labelledby="verification-heading"><h2 id="verification-heading">Verification gates</h2>
<div class="table-wrap"><table><thead><tr><th scope="col">Gate</th><th scope="col">State</th><th scope="col">Current work</th><th scope="col">Completion condition</th></tr></thead>
<tbody>${verification.map((gate) => `<tr><th scope="row">${escape(gate.title)}</th>
  <td>${stateBadge(gate.state)}</td><td>${escape(gate.focus)}${gate.evidence ? ` ${link(resolve(workspace, gate.evidence), "Evidence")}` : ""}</td>
  <td>${escape(gate.done_when)}</td></tr>`).join("")}</tbody></table></div>
${pairedDefects.error ? `<p>Paired native defect evidence needs review. ${escape(pairedDefects.error)}</p>` : ""}
${shadowDefects.map((defect) => defect.status === "rejected"
  ? `<p>Let-else shadow evidence needs review. ${escape(String(defect.reason))}</p>` : "").join("")}
${openObligations.length ? `<details><summary>${openObligations.length} open inventory obligations</summary>
${evidenceTable(["Obligation", "Phase", "Disposition", "Observation"], openObligations.map(({ id, phase, status, expected, note }) =>
  [id, phase, status, note ?? expected]))}</details>` : ""}
${nativeRelease?.length && pendingProofReceipts ? `
${progressMeters([{ label: "Required native release passes", count: nativeRelease.length - pendingProofReceipts.length, total: nativeRelease.length }], "")}
${pendingProofReceipts.length ? `<details><summary>${pendingProofReceipts.length} native release assertions without a pass receipt</summary>
${evidenceTable(["Source", "Selector", "Scope", "Receipt"], pendingProofReceipts.map(({ source, selector, scope, status }) =>
  [source, selector, scope, status === "ci-registered" ? "CI registered" : "Missing"]))}</details>` : ""}` : ""}</section>
<section aria-labelledby="presence-heading"><h2 id="presence-heading">Upstream test presence</h2>
${presence ? `
<p>${presence.scope.auditedRustSelectors} of ${presence.rust.passed} passing Rust selectors in census <code>${escape(presence.baseline.slice(0, 12))}</code>
have been audited for manifest presence. ${presence.scope.outsideSemanticSlice} are outside the semantics scope.
Input readiness checks the manifest and files. Saved comparisons cover each cohort's mapped observations.</p>
${progressMeters([
  { label: "Rust selectors audited", count: presence.scope.auditedRustSelectors, total: presence.rust.passed },
  ...(presence.targetNativeCore ? [{
    label: "Native core tests passed at the previous reference pin",
    count: presence.targetNativeCore.passed,
    total: presence.targetNativeCore.total,
  }] : []),
  ...(presence.completionNativeCore ? [{
    label: "Native core tests passed at the completion pin",
    count: presence.completionNativeCore.passed,
    total: presence.completionNativeCore.total,
  }] : []),
  ...(rustCounts && inScopeRust ? [
    { label: "In-scope Rust selectors registered", count: rustCounts.present, total: inScopeRust },
    { label: "In-scope Rust selectors input-ready", count: rustCounts.inputReady, total: inScopeRust },
    { label: "In-scope Rust selectors with saved agreement", count: rustCounts.agreed, total: inScopeRust },
  ] : []),
  ...presence.artifactFamilies.map((family) => ({
    label: family.id === "wasm-fixtures" ? "Wasm fixtures with an agreed stage" : "Embedded tests with an agreed runtime observation",
    count: family.agreed, total: family.denominator,
  })),
], "No upstream counts available")}
<p>The fixture rings count one or more agreed observations per fixture. The wrapper assertion audit tracks the remaining observations. <a href="wasm-snapshot-assertion-audit.md">Wasm snapshot assertion audit</a></p>
${outputContexts?.total ? `<p><strong>${outputContexts.agreed}/${outputContexts.total} original returning embedded tests</strong> have saved logical UTXO output context agreement. The completion-target output batch supplies ${outputContexts.completionTarget} of those comparisons.</p>` : ""}
${evidenceTable(["Cohort", "Total", "Outside scope", "Present", "Inputs ready", "Saved run", "Compared", "Agreed"], presence.families.map((family) =>
  [family.id, family.denominator, "excluded" in family ? family.excluded : 0, family.present, family.inputReady, family.savedRun, family.compared, family.agreed]))}
${presence.openSelectors.length ? `<details><summary>${presence.openSelectors.length} original in-scope selectors without saved agreement</summary>
<div class="table-wrap"><table><thead><tr><th scope="col">Native selector</th><th scope="col">KINK inputs</th><th scope="col">Remaining assertion</th></tr></thead>
<tbody>${presence.openSelectors.map(({ suite, selector, source, present, inputReady, compared, disposition }) =>
  `<tr><th scope="row">${escape(`${suite}::${selector}`)}<br><small>${link(resolve(workspace, "../..", source), "Native source")}</small></th>
  <td>${inputReady ? "Ready" : present ? "Registered" : "Missing"}</td>
  <td>${escape(disposition?.reason ?? (compared ? "Saved comparison differs" : "Comparison evidence pending"))}
  ${disposition?.evidence ? ` ${link(resolve(workspace, disposition.evidence), "Assertion audit")}` : ""}</td></tr>`).join("")}
</tbody></table></div></details>` : ""}
<details><summary>Rust runtime assertion variants</summary>
${evidenceTable(["Cohort", "Variants", "Saved agreement", "Compatibility agreement", "Canonical agreement", "Native-only registrations", "Archived agreement"],
  presence.families.flatMap((family) => {
    if (!("variantCounts" in family)) return [];
    const { denominator, current, compatibility, canonical, nativeOnly, archivedAgreed } = family.variantCounts;
    return [[family.id, denominator, current.agreed, compatibility.agreed, canonical.agreed, nativeOnly, archivedAgreed]];
  }))}
<p>A variant can have both compatibility and canonical evidence. Archived agreement can be older than the active specification.</p>
</details>
<details><summary>Other Rust observation variants</summary>
${evidenceTable(["Cohort", "Variants", "Present", "Inputs ready", "Compared", "Partial comparisons", "Native-only registrations"],
  presence.families.flatMap((family) => {
    if (!("mappedVariantCounts" in family)) return [];
    const { denominator, present, inputReady, compared, partialCompared, nativeOnly } = family.mappedVariantCounts;
    return [[family.id, denominator, present, inputReady, compared, partialCompared, nativeOnly]];
  }))}
</details>
<details><summary>Assertions observed only by native harnesses</summary>
${evidenceTable(["Selector", "Required independent observations", "Native-only assertions"], presence.families.flatMap((family) => {
  if (!("mappedVariantCounts" in family)) return [];
  return family.rows.flatMap(({ selector, mappedVariants }) => mappedVariants.flatMap(({ semantic_scope }) => semantic_scope ?
    [[`${family.native_suite}::${selector}`, semantic_scope.required_observations.join(", "), semantic_scope.native_only.join(" ")]] : []));
}))}
</details>
${presence.referenceFamilies.length ? `
<h3>Target changes and supplemental runs</h3>
<p>Fixture readiness includes exact proof inputs. Observation readiness counts selectors with inputs for all linked checks, including KRS comparisons, patterns, and independent model peers.</p>
${evidenceTable(["Cohort", "Revision", "Selectors", "KINK registered", "Fixtures ready", "Observation inputs ready", "Saved run", "Compared", "Agreed", "KRS scope verified", "Native pass", "Native CI only"],
  presence.referenceFamilies.map((family) => [family.id, family.revision.slice(0, 12), family.denominator, family.present,
    family.fixtureReady, family.inputReady, family.savedRun, family.compared, family.agreed, family.krsVerified,
    family.nativePassed, family.nativeCiRegistered]))}
<details><summary>Open target selectors</summary>
${evidenceTable(["Selector", "Package", "KINK fixture", "Observation input", "Native evidence", "Disposition", "Observation"], presence.referenceFamilies
  .filter(({ id }) => id === "target-delta").flatMap(({ rows }) => rows.filter(({ krsVerified }) => !krsVerified).map((row) =>
    [row.selector, row.owner, row.fixtureReady ? "Ready" : row.present ? "Registered" : "Missing", row.inputReady ? "Ready" : "Pending",
      row.nativeReceipt === "ci-registered" ? "CI receipt pending" : row.nativeReceipt === "passed" ? "Passed" : "Pending",
      row.disposition, row.observation])))}
</details>
` : ""}
${presence.artifactFamilies.length ? `
<h3>Wasm fixtures and embedded tests</h3>
<p>Independent inputs are cases with an available KRS stage. Saved comparisons here cover the recorded stage or runtime observation for each case.</p>
${evidenceTable(["Cohort", "Total", "Present", "Inputs ready", "Independent inputs ready", "Saved run", "Compared", "Agreed", "Snapshot or parked only"],
  presence.artifactFamilies.map((family) => [
    family.id, family.denominator, family.present, family.inputReady, family.runnable, family.savedRun,
    family.compared, family.agreed, family.snapshotOrParkedOnly,
  ]))}
<details><summary>Coverage by original snapshot observation</summary>
<p>Each comparison count covers cases with at least one linked comparison for that observation. A workspace counts as one fixture even when it has multiple contract entries. The assertion audit records the remaining parts of each native snapshot.</p>
${evidenceTable(["Cohort", "Native observation", "Original cases", "Scoped inputs ready", "Scoped comparisons", "Scoped agreement"],
  presence.artifactFamilies.flatMap((family) => family.nativeObservations.map((observation) =>
    [family.id, observation.name, observation.denominator, observation.inputReady, observation.compared, observation.agreed])))}
</details>
<details><summary>Independent comparisons by artifact</summary>
${evidenceTable(["Cohort", "Artifact", "Declared", "Inputs ready", "Saved run", "Compared", "Agreed"],
  presence.artifactFamilies.flatMap((family) => family.stages.filter(({ mode }) => mode === "independent").map((stage) =>
    [family.id, stage.name, stage.present, stage.inputReady, stage.savedRun, stage.compared, stage.agreed])))}
</details>
` : ""}
${presence.savedEvidenceIssues.length ? `<p>${presence.savedEvidenceIssues.length} saved evidence sources need review.</p>` : ""}
` : `<p>Presence audit unavailable. ${escape(presenceAudit.error)}</p>`}</section>
<div class="table-wrap"><table class="overview"><thead><tr><th scope="col">Package</th><th scope="col">Work state</th><th scope="col">Focus</th><th scope="col">Saved KINK evidence</th></tr></thead><tbody>${pages.map((page) => page.summary).join("")}</tbody></table></div>
${handoffs.length ? `<section aria-labelledby="handoffs-heading"><h2 id="handoffs-heading">Current package handoffs</h2>
<p>Verification here applies to the named artifact. Each package has its own completion gate below.</p>
<div class="table-wrap"><table><thead><tr><th scope="col">Artifact</th><th scope="col">Provider</th><th scope="col">Consumer</th><th scope="col">Status</th><th scope="col">Evidence or prerequisite</th></tr></thead><tbody>${handoffs.map((handoff) =>
  `<tr><th scope="row">${escape(handoff.artifact)}</th><td><a href="#${escape(handoff.from)}">${escape(handoff.from)}</a></td>
    <td><a href="#${escape(handoff.to)}">${escape(handoff.to)}</a></td><td>${stateBadge(handoff.state)}</td>
    <td>${escape(handoff.detail)}${handoff.evidence ? ` ${link(resolve(workspace, handoff.evidence), "Evidence")}` : ""}</td></tr>`).join("")}</tbody></table></div></section>` : ""}
${pages.map((page) => page.detail).join("")}
</main></body></html>\n`);
  await updateArchitectureCorpusIndex(pages.map(({ corpusIndex }) => corpusIndex));
  console.log(output);
}

async function runTracked(owner: string, corpus: string, verb: string, options: string[]) {
  const { packages } = await loadPackages();
  const item = packages.find(({ id }) => id === owner);
  if (!item?.inScope) throw new Error(`${owner} is outside the implementation scope`);
  const path = resolve(workspace, corpus);
  if (!(await corpusList(item.directory, item.shared_corpora)).includes(path)) throw new Error(`${corpus} is outside ${owner}`);
  if (item.parked_corpora?.some(parked => resolve(workspace, parked) === path)) throw new Error(`${corpus} is parked`);
  if (!["compare", "query", "coverage", "run"].includes(verb)) {
    throw new Error("Tracked runs support compare, query, coverage, and mutation runs");
  }
  const scopeOptions = new Set(["--corpus", "--package", "--package-id", "--definition", "--manifest-path", "--output"]);
  if (options.some((option) => scopeOptions.has(option.split("=")[0]))) {
    throw new Error("Select the corpus through the tracked run arguments");
  }

  await mkdir(runsDirectory, { recursive: true });
  const id = crypto.randomUUID();
  const runRecord = join(runsDirectory, `${id}.json`);
  const report = join(runsDirectory, `${id}.report.json`);
  const format = verb === "query" ? [] : ["--output", "json"];
  const directory = resolve(workspace, item.directory);
  const isSibling = dirname(directory) === dirname(workspace);
  const cwd = isSibling && await Bun.file(join(directory, "Cargo.toml")).exists() ? directory : workspace;
  const krs = Bun.env.KRS ?? "krs";
  const command = [krs.includes(sep) ? resolve(workspace, krs) : krs, "kink", verb, "--corpus", path, ...options, ...format];
  const processRun = Bun.spawn(command, { cwd, stdout: Bun.file(report), stderr: "inherit" });
  const run: Run = { id, owner, corpus, command, cwd, pid: processRun.pid, started: new Date().toISOString() };
  await atomicWrite(runRecord, JSON.stringify(run));
  await render().catch((error: unknown) => {
    console.error("Progress page could not be refreshed while the KINK run was starting.", error);
  });
  const kinkExit = await processRun.exited;
  let incompleteChecks = 0;
  let observerFailures = 0;
  let inconclusiveExpectations = 0;
  if (verb === "compare") {
    const result: {
      checks?: { required: boolean; verdict: string }[];
      rows?: { required: boolean; failure?: unknown }[];
    } | undefined = await Bun.file(report).json().catch(() => undefined);
    incompleteChecks = result?.checks?.filter(({ required, verdict }) => required && verdict === "inconclusive").length ?? 0;
    observerFailures = result?.rows?.filter(({ required, failure }) => required && failure).length ?? 0;
  }
  if ((verb === "query" || verb === "run" || verb === "coverage") && kinkExit === 0) {
    const result: { programs?: { expectation?: { verdict?: string } }[] } = await Bun.file(report).json();
    inconclusiveExpectations = result.programs?.filter(({ expectation }) => expectation?.verdict === "inconclusive").length ?? 0;
  }
  const incomplete = incompleteChecks || observerFailures || inconclusiveExpectations;
  const exit = kinkExit === 0 && incomplete ? 3 : kinkExit;
  const detail = incomplete ? { kinkExit, incompleteChecks, observerFailures, inconclusiveExpectations } : {};
  await atomicWrite(runRecord, JSON.stringify({ ...run, exit, ...detail, finished: new Date().toISOString() }));
  await render();
  process.exitCode = exit ?? 1;
}

const [mode, owner, corpus, verb, ...options] = Bun.argv.slice(2);
if (mode === undefined) await render();
else if (mode === "run" && owner && corpus && verb) await runTracked(owner, corpus, verb, options);
else throw new Error("Usage: bun progress.ts [run <package> <corpus> <compare|query|coverage|run> [KINK options]]");
