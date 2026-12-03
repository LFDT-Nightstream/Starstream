import { stat, mkdir, readdir, rename } from "node:fs/promises";
import { basename, dirname, join, relative, resolve, sep } from "node:path";
import { parse } from "smol-toml";
import { verifyPairedNativeDefects, type PairedNativeDefect } from "./kink-evidence.ts";
import { auditUpstreamPresence } from "./upstream-presence.ts";

type PackageState = {
  id: string; directory?: string; state: string; focus: string; assignment?: string;
  shared_corpora?: string[]; parked_corpora?: string[];
};
type Handoff = {
  artifact: string; from: string; to: string; state: "working" | "waiting" | "verified";
  detail: string; evidence?: string;
};
type SharedAssignment = { name: string; state: "working" | "waiting" | "verified"; focus: string };
type VerificationState = { id: string; state: "working" | "waiting" | "verified"; focus: string; evidence?: string };
type RevisionStatus = { starstream: string; state: string; focus: string };
type NativeBaseline = { branch_update?: RevisionStatus; wasm_upstream_preview?: RevisionStatus };
type Progress = {
  package: PackageState[]; verification: VerificationState[]; handoff?: Handoff[]; shared_assignment?: SharedAssignment;
};
type PackageGate = { id: string; directory: string; checks: string[] };
type Roadmap = {
  reference_target: { starstream: string; k_rust: string };
  verification_gate: { id: string; title: string; done_when: string }[];
  package_gate: PackageGate[];
};
type Inventory = {
  baseline: { starstream: string; k_rust: string };
  corpora: Record<string, string>;
  obligation: {
    id: string; phase: string; status: string; expected: string; note?: string;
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
  return { roadmap, packages, handoffs, verification, sharedAssignment: progress.shared_assignment };
}

const escape = (value: unknown) => String(value ?? "").replace(/[&<>"']/g, (character) => ({
  "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;",
})[character]!);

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
  const wasmDirectory = "../../wasm-krs";
  const entries = [...groups, { name: "wasm-krs", directory: wasmDirectory, corpora: await corpusList(wasmDirectory) }];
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
  const [{ roadmap, packages, handoffs, verification, sharedAssignment }, runs, inventory, presenceAudit, nativeBaseline] = await Promise.all([
    loadPackages(), readRuns(), readToml<Inventory>(join(docs, "parity-inventory.toml")),
    auditUpstreamPresence().then((summary) => ({ summary, error: undefined }))
      .catch((error: unknown) => ({ summary: undefined, error: String(error) })),
    readToml<NativeBaseline>(join(docs, "native-baseline.toml")),
  ]);
  const presence = presenceAudit.summary;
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
  const openObligations = applicable.filter(({ id, status }) => status !== "verified" && !pairedDefects.ids.has(id));
  const openProofSelectors = presence?.openSelectors.filter(({ suite }) => suite.startsWith("starstream-proving-runtime/")).length;
  const openCompilerSelectors = presence?.openSelectors.filter(({ suite }) => suite.startsWith("starstream-to-wasm/")).length;
  const pendingProofReceipts = presence?.referenceFamilies
    .find(({ id }) => id === "target-delta")?.rows
    .filter(({ nativeReceipt, krsVerified }) => nativeReceipt === "ci-registered" && !krsVerified).length;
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
  .state:is([data-state="on hold"], [data-state="waiting"]) { background: #fff0d7; color: #754700; }
  .state[data-state="older emission"] { background: #fbe4e4; color: #8a3136; }
  .state[data-state="parked"] { background: #eee8fa; color: #563781; }
  .state[data-state="verified"] { background: #dff3e2; color: #1b622e; }
  .assignment { display: block; color: #465c60; margin-top: .28rem; }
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
<header><a href="#completion">Path to 100%</a> · <a href="architecture.html#review">Current architecture and gaps</a> · <a href="architecture.html#adapter-boundary">Rules, adapters and native references</a> · <a href="progress.toml">Work assignments</a>
<h1>Starstream semantics progress</h1>
<p>Target Starstream <code>${escape(target.starstream.slice(0, 12))}</code> · k-rust <code>${escape(target.k_rust.slice(0, 12))}</code><br>
<a href="parity-inventory.toml">Inventory</a> evidence baseline <code>${escape(inventory.baseline.starstream.slice(0, 12))}</code> · Report generated ${new Date().toISOString()}</p>
${nativeBaseline.branch_update ? `<p>Native revision on the branch <code>${escape(nativeBaseline.branch_update.starstream.slice(0, 12))}</code> ${stateBadge(nativeBaseline.branch_update.state)}<br>${escape(nativeBaseline.branch_update.focus)} <a href="native-baseline.toml">Revision audit</a></p>` : ""}
${nativeBaseline.wasm_upstream_preview ? `<p>Upstream Wasm preview <code>${escape(nativeBaseline.wasm_upstream_preview.starstream.slice(0, 12))}</code> ${stateBadge(nativeBaseline.wasm_upstream_preview.state)}<br>${escape(nativeBaseline.wasm_upstream_preview.focus)} <a href="native-baseline.toml">Preview evidence</a></p>` : ""}
${progressMeters([inventoryMetric], "No applicable baseline obligations")}
<p><strong>${assignedLanes.size} assigned package ${assignedLanes.size === 1 ? "lane" : "lanes"}</strong> · ${activeRuns.length} active tracked KINK ${activeRuns.length === 1 ? "run" : "runs"} at generation</p>
${sharedAssignment ? `<p><strong>Shared assignment</strong> · ${escape(sharedAssignment.name)} ${stateBadge(sharedAssignment.state)}<br>${escape(sharedAssignment.focus)}</p>` : ""}
<p>Each ring shows saved evidence within its stated denominator. The same source can have separate parser, checker, guest and native observations. The cohort tables below distinguish canonical stage comparisons, compatibility flows and native-only evidence. Coverage badges compare a receipt to the emitted K. The architecture page identifies the current owner and remaining work for each boundary.</p></header>
<section id="completion" aria-labelledby="completion-heading">
<h2 id="completion-heading">Path to 100% at the parity target</h2>
<p>${rustCounts && inScopeRust ? `<strong>${rustCounts.present}/${inScopeRust} original Rust selectors registered</strong> and <strong>${rustCounts.agreed}/${inScopeRust} with saved agreement</strong>. ` : ""}
<strong>${inventoryMetric.count}/${applicable.length} applicable obligations marked verified</strong>, with ${pairedDefects.ids.size} additional paired native defect dispositions and ${openObligations.length} obligations still open.
Completion requires all three gates below at the same target, including each applicable assertion within an aggregate wrapper. Coverage percentages track the rules exercised by a run. The hill-climb gate accounts for remaining rules and meaningful mutants.</p>
<div class="completion-graph" role="group" aria-label="Dependency graph from pin reconciliation and parallel work through integration to the final parity gate">
  <div class="completion-step">
    <h3>Target pin and assertion list</h3>
    <p>Use <code>${escape(target.starstream.slice(0, 12))}</code> for new receipts and start from the existing assertion map. Each lane can begin with its named fixtures.</p>
    <p><a href="native-baseline.toml">Revision evidence</a></p>
  </div>
  <div class="completion-arrow" aria-hidden="true">→</div>
  <div class="completion-lanes">
    <h3>Parallel work at the frozen target</h3>
    <div class="completion-step" data-kind="external">
      <h4>Native release proof runner</h4>
      <p>Release proof execution is on hold. The inactive workflow example records how to collect satisfiability and tamper outcomes${openProofSelectors === undefined ? "" : ` for ${openProofSelectors} baseline selectors`}${pendingProofReceipts === undefined ? "" : ` and the ${pendingProofReceipts} pending target receipts`}.</p>
      <p><a href="proof-assertion-audit.md">Exact selectors and commands</a></p>
    </div>
    <div class="completion-step" data-kind="external">
      <h4>Typed source origins and compiler assertions</h4>
      <p>Preserve occurrences through k-rust parsing and the checked graph, then compare exact label ranges and the scoped helper codegen refusal. Typed expression comparisons can proceed in parallel${openCompilerSelectors === undefined ? "" : ` across the ${openCompilerSelectors} open compiler selectors`}.</p>
      <p><a href="krs-typed-source-origins.md">Source origin dependency</a> · <a href="wasm-snapshot-assertion-audit.md">Wrapper assertions</a></p>
    </div>
    <div class="completion-step">
      <h4>Grammar, names and static resource rules</h4>
      <p>Group grammar by production and name resolution with module visibility. Agree on disclosure, capability and resource-use behavior at shared checked terms, then add original cases, neighboring negatives and mutations.</p>
      <p><a href="parity-inventory.toml">Open obligation IDs</a></p>
    </div>
    <div class="completion-step">
      <h4>Handler capture and host transitions</h4>
      <p>Settle mutable capture and its visibility across suspension. In the same shared runtime, verify callback, rejection and rollback behavior against the observable native guest and host state.</p>
      <p><a href="semantics-review.md#enclosing-locals-in-effect-handlers">Handler evidence</a> · <a href="../../cardano-ledger-krs/kink/host-rejection/reentry/README.md">Host recovery evidence</a></p>
    </div>
    <div class="completion-step" data-kind="external">
      <h4>Attached-token transaction replay</h4>
      <p>Resolve distinct native trace refusals and specify the missing detach transition. Verify full replay through finalization before binding the projected trace and outputs to the proof statement.</p>
      <p><a href="../integration/kink/loaded-token-transfer/traced/README.md">Attached-token evidence</a></p>
    </div>
  </div>
  <div class="completion-arrow" aria-hidden="true">→</div>
  <div class="completion-step">
    <h3>Integrate and refresh evidence</h3>
    <p>Reconcile the earlier census against the target selector by selector using the existing core receipt and the boundary delta. Join native receipts and KRS witnesses at their named boundaries. Refresh affected locks and audit all disagreements.</p>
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
  <dd>Start release proof runner setup and the k-rust source-origin work alongside the local batches. Keep the broader typed Wasm emitter on its own milestone. The original helper codegen label has a narrow assertion that still needs a disposition or executable evidence.</dd>
  <dt>Refresh evidence where it can change a decision</dt>
  <dd>Run each changed boundary’s focused cases at integration. Evidence from its previous definition stays provisional until refreshed. Run the complete in-scope campaign once on the final integrated definitions. Classify unreachable or equivalent rules with a reason and keep unexplained results open.</dd>
</dl>
</section>
<section aria-labelledby="verification-heading"><h2 id="verification-heading">Verification gates</h2>
<div class="table-wrap"><table><thead><tr><th scope="col">Gate</th><th scope="col">State</th><th scope="col">Current work</th><th scope="col">Completion condition</th></tr></thead>
<tbody>${verification.map((gate) => `<tr><th scope="row">${escape(gate.title)}</th>
  <td>${stateBadge(gate.state)}</td><td>${escape(gate.focus)}${gate.evidence ? ` ${link(resolve(workspace, gate.evidence), "Evidence")}` : ""}</td>
  <td>${escape(gate.done_when)}</td></tr>`).join("")}</tbody></table></div>
${inventory.baseline.starstream !== target.starstream || inventory.baseline.k_rust !== target.k_rust
  ? `<p>The inventory evidence baseline and verification target have different pins.</p>` : ""}
${pairedDefects.error ? `<p>Paired native defect evidence needs review. ${escape(pairedDefects.error)}</p>` : ""}
${openObligations.length ? `<details><summary>${openObligations.length} open inventory obligations</summary>
${evidenceTable(["Obligation", "Phase", "Disposition", "Observation"], openObligations.map(({ id, phase, status, expected, note }) =>
  [id, phase, status, note ?? expected]))}</details>` : ""}</section>
<section aria-labelledby="presence-heading"><h2 id="presence-heading">Upstream test presence</h2>
${presence ? `
<p>${presence.scope.auditedRustSelectors} of ${presence.rust.passed} passing Rust selectors in census <code>${escape(presence.baseline.slice(0, 12))}</code>
have been audited for manifest presence. ${presence.scope.outsideSemanticSlice} are outside the semantics scope.
Input readiness checks the manifest and files. Saved comparisons cover each cohort's mapped observations.</p>
${progressMeters([
  { label: "Rust selectors audited", count: presence.scope.auditedRustSelectors, total: presence.rust.passed },
  ...(presence.targetNativeCore ? [{
    label: "Native core tests passed at target",
    count: presence.targetNativeCore.passed,
    total: presence.targetNativeCore.total,
  }] : []),
  ...(rustCounts && inScopeRust ? [
    { label: "In-scope Rust selectors registered", count: rustCounts.present, total: inScopeRust },
    { label: "In-scope Rust selectors input-ready", count: rustCounts.inputReady, total: inScopeRust },
    { label: "In-scope Rust selectors with saved agreement", count: rustCounts.agreed, total: inScopeRust },
  ] : []),
  ...presence.artifactFamilies.map((family) => ({
    label: family.id === "wasm-fixtures" ? "Wasm fixtures with stage agreement" : "Embedded tests with runtime agreement",
    count: family.agreed, total: family.denominator,
  })),
], "No upstream counts available")}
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
${evidenceTable(["Cohort", "Revision", "Selectors", "KINK registered", "Inputs ready", "Saved run", "Compared", "Agreed", "KRS scope verified", "Native pass", "Native CI only"],
  presence.referenceFamilies.map((family) => [family.id, family.revision.slice(0, 12), family.denominator, family.present,
    family.inputReady, family.savedRun, family.compared, family.agreed, family.krsVerified, family.nativePassed, family.nativeCiRegistered]))}
<details><summary>Open target selectors</summary>
${evidenceTable(["Selector", "Package", "KINK input", "Native evidence", "Disposition", "Observation"], presence.referenceFamilies
  .filter(({ id }) => id === "target-delta").flatMap(({ rows }) => rows.filter(({ krsVerified }) => !krsVerified).map((row) =>
    [row.selector, row.owner, row.inputReady ? "Ready" : row.present ? "Registered" : "Missing",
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
  await render();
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
  if ((verb === "run" || verb === "coverage") && kinkExit === 0) {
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
