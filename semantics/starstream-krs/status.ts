#!/usr/bin/env bun
// Live status reporter for all canonical KRS/KINK corpora across semantics/.
// Reads canonical FLOW.toml, PATTERNS.toml, MUTATIONS.toml, definition.k,
// and kink.lock files and renders Lighthouse-style progress.html.

import { existsSync, readdirSync, readFileSync, statSync, writeFileSync } from "node:fs";
import { dirname, join, relative, resolve } from "node:path";
import { parse as parseToml } from "smol-toml";

const workspaceDir = import.meta.dir;
const semanticsDir = resolve(workspaceDir, "..");
const repoRoot = resolve(semanticsDir, "..");
const outHtml = join(workspaceDir, "docs", "progress.html");

type BlockerBadge = {
  kind: "prompt" | "pending" | "decision" | "parked";
  label: string;
  detail: string;
};

type CorpusRow = {
  path: string;
  crateGroup: string;
  spec: string;
  cases: number;
  patterns: number;
  mutations: number;
  waivers: number;
  pendingFlips: number;
  defKb: number | null;
  defRules: number;
  locked: boolean;
  // [coverage]
  hasCoverage: boolean;
  hasTier2: boolean;
  rulesOpen: number | null;
  ownRulesOpen: number | null;
  sharedRulesOpen: number;
  syntaxDesugarOpen: number;
  rulesWaived: number;
  reqsOpen: number | null;
  syntaxOpen: number | null;
  parserProdOpen: number | null;
  flipsTotal: number;
  flipsDistinguished: number;
  flipsWaived: number;
  flipsUnreached: number;
  flipsUndistinguished: number;
  flipsRefused: number;
  flipsUnknown: number;
  flipsEquivalent: number;
  // [query]
  queryPassed: number;
  queryTotal: number;
  queryFailed: number;
  claimsHolds: number;
  claimsTotal: number;
  // [run]
  mutKilled: number;
  mutSurvived: number;
  mutOther: number;
  mutTotal: number;
  // [compare]
  hasRequiredCompare: boolean;
  compareEqual: number;
  compareTotal: number;
  comparePrograms: number;
  comparedPrograms: number;
  optionalDifferences: number;
  optionalInconclusive: number;
  optionalInapplicable: number;
  skippedRows: number;
  // trust boundaries (Prompt 36)
  assumedTotals: number;
  lockParseError: string | null;
  // derived dispositions
  blockers: BlockerBadge[];
};

// Small table ONLY for non-inferable human/product dispositions (decisions, parked scope).
// Everything else (shared #[k::desugar] rules, not-yet-run large-corpus locks, [[coverage.pending]])
// is auto-derived directly from kink.lock + FLOW.toml.
const STATIC_DISPOSITIONS: Record<string, BlockerBadge[]> = {
  "starstream-krs/emit-wasm/kink/core": [
    { kind: "parked", label: "Parked (Phase 4)", detail: "Unpark after language semantics & decisions close" },
  ],
  "starstream-krs/emit-wasm/kink/script-abi": [
    { kind: "parked", label: "Parked (Phase 4)", detail: "Unpark after language semantics & decisions close" },
  ],
};

function findFlows(dir: string): string[] {
  const out: string[] = [];
  for (const entry of readdirSync(dir)) {
    if (["target", "node_modules", ".kink-flow", ".git"].includes(entry)) continue;
    const full = join(dir, entry);
    const st = statSync(full);
    if (st.isDirectory()) out.push(...findFlows(full));
    else if (entry === "FLOW.toml") out.push(full);
  }
  return out.sort();
}

function countGlob(baseDir: string, pattern: string): number {
  const glob = new Bun.Glob(pattern);
  let n = 0;
  for (const _ of glob.scanSync({ cwd: baseDir, onlyFiles: true })) n++;
  return n;
}

function countTomlHeaders(filePath: string, header: string): number {
  if (!existsSync(filePath)) return 0;
  const re = new RegExp(`^\\[\\[${header}\\]\\]`, "gm");
  return (readFileSync(filePath, "utf8").match(re) ?? []).length;
}

function countCaseFile(casePath: string): number {
  if (!existsSync(casePath)) return 0;
  try {
    const doc = parseToml(readFileSync(casePath, "utf8"), { integersAsBigInt: true }) as Record<string, any>;
    if (Array.isArray(doc.case)) return doc.case.length;
    const dataFile = doc.case?.["$data-file"];
    if (typeof dataFile === "string") {
      const jsonPath = resolve(dirname(casePath), dataFile);
      if (existsSync(jsonPath)) {
        const data = JSON.parse(readFileSync(jsonPath, "utf8"));
        if (Array.isArray(data)) return data.length;
        if (Array.isArray(data?.case)) return data.case.length;
      }
    }
    return 1;
  } catch {
    const c = countTomlHeaders(casePath, "case");
    return c > 0 ? c : 1;
  }
}

function readPatternExpectations(dir: string, patternFiles: Set<string>): { count: number; expectNo: Set<string> } {
  let count = 0;
  const expectNo = new Set<string>();
  for (const pf of patternFiles) {
    const full = join(dir, pf);
    if (!existsSync(full)) continue;
    try {
      const doc = parseToml(readFileSync(full, "utf8"), { integersAsBigInt: true }) as Record<string, any>;
      const list = Array.isArray(doc.pattern) ? doc.pattern : [];
      count += list.length;
      for (const p of list) {
        if (typeof p?.id === "string" && (p.expect === "no" || p.expect === "miss")) {
          expectNo.add(p.id);
        }
      }
    } catch {
      count += countTomlHeaders(full, "pattern");
    }
  }
  return { count, expectNo };
}

// Classify whether an open rule ID belongs to an imported/shared helper module rather than the corpus's own module.
function isSharedLibraryRule(corpusRel: string, spec: string, ruleId: string): boolean {
  const clean = ruleId.replace(/^rule:/, "");
  // Cross-crate rule (e.g. starstream_syntax::* inside starstream-typed-ast)
  if (!clean.startsWith("crate::")) return true;
  const mod = clean.split("::")[1] ?? "";
  // Ledger modes sharing reference / rpc_interface / account / lookup
  if (corpusRel.startsWith("starstream-ledger-krs/")) {
    const ownMod = spec.split(":")[1]?.replace(/-/g, "_") ?? "";
    return mod !== ownMod && ["reference", "rpc_interface", "account", "lookup"].includes(mod);
  }
  // typed-ast:component-interface importing unused crate-wide modules
  if (corpusRel === "starstream-krs/typed-ast/kink") {
    return mod !== "component_interface" && mod !== "component_exports";
  }
  // syntax:isolated-comment importing core syntax literal/radix helpers
  if (corpusRel === "starstream-krs/syntax/kink/isolated-comment") {
    return true;
  }
  return false;
}

function deriveBlockers(r: Omit<CorpusRow, "blockers">): BlockerBadge[] {
  const out: BlockerBadge[] = [];
  const isParked = Boolean(STATIC_DISPOSITIONS[r.path]?.some((b) => b.kind === "parked"));

  if (r.syntaxDesugarOpen > 0) {
    out.push({
      kind: "pending",
      label: "Syntax desugar",
      detail: `${r.syntaxDesugarOpen} starstream_syntax desugar/quoted rules`,
    });
  }

  const otherShared = r.sharedRulesOpen - r.syntaxDesugarOpen;
  if (otherShared > 0) {
    out.push({
      kind: "pending",
      label: "Shared open",
      detail: `${otherShared} cross-crate helper rule${otherShared === 1 ? "" : "s"}`,
    });
  }

  if (r.ownRulesOpen !== null && r.ownRulesOpen > 0) {
    out.push({
      kind: "pending",
      label: "Open rules",
      detail: `${r.ownRulesOpen} own open rule${r.ownRulesOpen === 1 ? "" : "s"}`,
    });
  }

  if (r.pendingFlips > 0) {
    out.push({
      kind: "pending",
      label: "[[coverage.pending]]",
      detail: `${r.pendingFlips} consistency-open flip${r.pendingFlips === 1 ? "" : "s"} tracked`,
    });
  }

  const unwaivedFlipGaps: string[] = [];
  if (r.flipsRefused > r.pendingFlips) unwaivedFlipGaps.push(`${r.flipsRefused - r.pendingFlips} refused`);
  if (r.flipsUndistinguished > 0) unwaivedFlipGaps.push(`${r.flipsUndistinguished} undist`);
  if (r.flipsUnknown > 0) unwaivedFlipGaps.push(`${r.flipsUnknown} unknown`);
  if (r.flipsUnreached > 0) unwaivedFlipGaps.push(`${r.flipsUnreached} unreached`);
  if (unwaivedFlipGaps.length > 0) {
    out.push({
      kind: "pending",
      label: "Flip gaps",
      detail: unwaivedFlipGaps.join(" · "),
    });
  }

  if (r.mutSurvived > 0 || r.mutOther > 0) {
    const parts: string[] = [];
    if (r.mutSurvived > 0) parts.push(`${r.mutSurvived} survived`);
    if (r.mutOther > 0) parts.push(`${r.mutOther} error/other`);
    out.push({
      kind: "decision",
      label: "Mutation gaps",
      detail: parts.join(" · "),
    });
  }

  if (r.queryFailed > 0 || (r.claimsTotal > 0 && r.claimsHolds < r.claimsTotal)) {
    const parts: string[] = [];
    if (r.queryFailed > 0) parts.push(`${r.queryFailed} failed pats`);
    if (r.claimsHolds < r.claimsTotal) parts.push(`${r.claimsTotal - r.claimsHolds} failed claims`);
    out.push({
      kind: "decision",
      label: "Query gaps",
      detail: parts.join(" · "),
    });
  }

  if (r.lockParseError) {
    out.push({
      kind: "decision",
      label: "Lock error",
      detail: r.lockParseError,
    });
  }

  if (r.compareTotal > 0 && r.compareEqual < r.compareTotal) {
    out.push({
      kind: "decision",
      label: "Compare gaps",
      detail: `${r.compareTotal - r.compareEqual}/${r.compareTotal} required comparisons failing`,
    });
  }

  const missingSections: string[] = [];
  const sharesParentCoverage = r.path === "cardano-ledger-krs/kink";
  if (!r.hasCoverage && !isParked && !sharesParentCoverage) {
    missingSections.push("coverage");
  }
  if (r.patterns > r.queryTotal && !isParked) missingSections.push(`${r.patterns - r.queryTotal} patterns`);
  if (r.mutations > r.mutTotal && !isParked) missingSections.push(`${r.mutations - r.mutTotal} mutations`);
  if (r.hasRequiredCompare && r.compareTotal === 0 && !isParked) missingSections.push("compare");
  if (missingSections.length > 0) {
    out.push({
      kind: "pending",
      label: "Missing lock results",
      detail: `${missingSections.join(" · ")}`,
    });
  }

  for (const extra of STATIC_DISPOSITIONS[r.path] ?? []) {
    out.push(extra);
  }

  return out;
}

function parseCorpus(flowPath: string): CorpusRow {
  const dir = dirname(flowPath);
  const rel = relative(semanticsDir, dir);
  const crateGroup = rel.startsWith("starstream-krs/")
    ? rel.split("/").slice(0, 2).join("/")
    : rel.split("/")[0];

  const rawFlow = readFileSync(flowPath, "utf8");
  const flow = parseToml(rawFlow, { integersAsBigInt: true }) as Record<string, any>;

  const krs = flow.spec?.krs;
  const spec = krs
    ? `${krs.package}:${krs.definition}`
    : flow.spec?.main_module ?? flow.spec?.entry ?? "raw";

  let cases = 0;
  for (const prog of (flow.program ?? []) as Record<string, any>[]) {
    if (typeof prog.files === "string") cases += countGlob(dir, prog.files);
    else if (typeof prog.cases === "string") {
      const glob = new Bun.Glob(prog.cases);
      for (const relCase of glob.scanSync({ cwd: dir, onlyFiles: true })) {
        cases += countCaseFile(join(dir, relCase));
      }
    } else if (prog.id || prog.file || prog.text) {
      cases += 1;
    }
  }

  const patternFiles = new Set<string>();
  for (const p of (flow.patterns ?? []) as Record<string, any>[]) {
    if (typeof p.files === "string") patternFiles.add(p.files);
  }
  if (existsSync(join(dir, "PATTERNS.toml"))) patternFiles.add("PATTERNS.toml");
  const { count: patterns, expectNo } = readPatternExpectations(dir, patternFiles);

  let mutations = 0;
  for (const mf of ["MUTATIONS.toml", "SEMANTIC_MUTATIONS.toml"]) {
    mutations += countTomlHeaders(join(dir, mf), "mutation");
  }

  const waivers = Array.isArray(flow.waiver) ? flow.waiver.length : 0;
  const pendingFlips = Array.isArray(flow.coverage?.pending) ? flow.coverage.pending.length : 0;
  const defPath = join(dir, "definition.k");
  let defKb: number | null = null;
  let defRules = 0;
  if (existsSync(defPath)) {
    defKb = Math.round(statSync(defPath).size / 1024);
    const defText = readFileSync(defPath, "utf8");
    defRules = (defText.match(/^\s*rule\b/gm) ?? []).length;
  }

  let hasCoverage = false;
  let hasTier2 = false;
  let rulesOpen: number | null = null;
  let ownRulesOpen: number | null = null;
  let sharedRulesOpen = 0;
  let syntaxDesugarOpen = 0;
  let rulesWaived = 0;
  let reqsOpen: number | null = null;
  let syntaxOpen: number | null = null;
  let parserProdOpen: number | null = null;
  let flipsTotal = 0;
  let flipsDistinguished = 0;
  let flipsWaived = 0;
  let flipsUnreached = 0;
  let flipsUndistinguished = 0;
  let flipsRefused = 0;
  let flipsUnknown = 0;
  let flipsEquivalent = 0;

  let queryPassed = 0;
  let queryTotal = 0;
  let queryFailed = 0;
  let claimsHolds = 0;
  let claimsTotal = 0;

  let mutKilled = 0;
  let mutSurvived = 0;
  let mutOther = 0;
  let mutTotal = 0;

  const hasRequiredCompare =
    ((flow.implementation ?? []) as Record<string, any>[]).some((impl) =>
      ((impl.views ?? []) as Record<string, any>[]).some((v) => v.required === true),
    ) ||
    ((flow.check ?? []) as Record<string, any>[]).some((c) => c.required !== false);
  let compareEqual = 0;
  let compareTotal = 0;
  const comparePrograms = new Set<string>();
  const comparedPrograms = new Set<string>();
  let optionalDifferences = 0;
  let optionalInconclusive = 0;
  let optionalInapplicable = 0;
  let skippedRows = 0;
  let assumedTotals = 0;
  let lockParseError: string | null = null;

  const lockPath = join(dir, "kink.lock");
  const locked = existsSync(lockPath);
  if (locked) {
    try {
      const lock = parseToml(readFileSync(lockPath, "utf8"), { integersAsBigInt: true }) as Record<string, any>;

      if (lock.coverage) {
        hasCoverage = true;
        hasTier2 = Boolean(lock.coverage.flips?.run);
        if (lock.coverage.rules) {
          const openList: string[] = Array.isArray(lock.coverage.rules.open) ? lock.coverage.rules.open : [];
          rulesOpen = openList.length;
          sharedRulesOpen = openList.filter((id) => isSharedLibraryRule(rel, spec, id)).length;
          syntaxDesugarOpen = openList.filter((id) => id.replace(/^rule:/, "").startsWith("starstream_syntax::")).length;
          ownRulesOpen = rulesOpen - sharedRulesOpen;
          rulesWaived = Array.isArray(lock.coverage.rules.waived) ? lock.coverage.rules.waived.length : 0;
        }
        if (lock.coverage.requirements) {
          reqsOpen = Array.isArray(lock.coverage.requirements.open) ? lock.coverage.requirements.open.length : 0;
        }
        if (lock.coverage.syntax) {
          syntaxOpen = Array.isArray(lock.coverage.syntax.open) ? lock.coverage.syntax.open.length : 0;
        }
        if (lock.coverage.parser_productions) {
          parserProdOpen = Array.isArray(lock.coverage.parser_productions.open)
            ? lock.coverage.parser_productions.open.length
            : 0;
        }
        for (const f of (lock.coverage.flip ?? []) as Record<string, any>[]) {
          flipsTotal++;
          switch (f.status) {
            case "distinguished":
              flipsDistinguished++;
              break;
            case "waived":
              flipsWaived++;
              break;
            case "unreached":
              flipsUnreached++;
              break;
            case "undistinguished":
              flipsUndistinguished++;
              break;
            case "refused":
              flipsRefused++;
              break;
            case "unknown":
              flipsUnknown++;
              break;
            case "equivalent":
              flipsEquivalent++;
              break;
          }
        }
      }

      const optionalChecks = new Set<string>(
        ((flow.check ?? []) as Record<string, any>[])
          .filter((c) => c.required === false && typeof c.name === "string")
          .map((c) => c.name),
      );
      for (const row of [...(lock.compare?.verdict ?? []), ...(lock.compare?.check ?? [])]) {
        comparePrograms.add(row.program);
        if (row.verdict === "not-compared") {
          skippedRows++;
          continue;
        }
        if (row.required === false || optionalChecks.has(row.check)) {
          if (row.verdict === "different" || row.verdict === "does-not-hold") optionalDifferences++;
          if (row.verdict === "inconclusive") optionalInconclusive++;
          if (row.verdict === "could-not-apply") optionalInapplicable++;
          continue;
        }
        comparedPrograms.add(row.program);
        compareTotal++;
        if (["holds", "equal", "agree"].includes(row.verdict)) compareEqual++;
      }

      for (const q of (lock.query?.pattern ?? []) as Record<string, any>[]) {
        queryTotal++;
        const isAbsence = typeof q.id === "string" && expectNo.has(q.id);
        const passed = isAbsence ? q.status === "open" : q.status === "hit";
        if (passed) queryPassed++;
        else queryFailed++;
        for (const cl of (q.claims ?? []) as Record<string, any>[]) {
          claimsTotal++;
          if (cl.verdict === "holds") claimsHolds++;
        }
      }

      for (const m of (lock.run?.mutation ?? []) as Record<string, any>[]) {
        mutTotal++;
        if (m.status === "killed") mutKilled++;
        else if (m.status === "survived") mutSurvived++;
        else if (!["waived", "equivalent", "unkillable"].includes(m.status)) mutOther++;
      }

      const assumedTable =
        lock.coverage?.assumed_totals ??
        lock.run?.assumed_totals ??
        lock.compare?.assumed_totals ??
        lock.query?.assumed_totals;
      if (assumedTable && typeof assumedTable === "object") {
        assumedTotals = Object.keys(assumedTable).length;
      }
    } catch (err) {
      lockParseError = err instanceof Error ? err.message : String(err);
      console.error(`status.ts: failed to parse ${lockPath}: ${lockParseError}`);
    }
  }

  const base = {
    path: rel,
    crateGroup,
    spec,
    cases,
    patterns,
    mutations,
    waivers,
    pendingFlips,
    defKb,
    defRules,
    locked,
    hasCoverage,
    hasTier2,
    rulesOpen,
    ownRulesOpen,
    sharedRulesOpen,
    syntaxDesugarOpen,
    rulesWaived,
    reqsOpen,
    syntaxOpen,
    parserProdOpen,
    flipsTotal,
    flipsDistinguished,
    flipsWaived,
    flipsUnreached,
    flipsUndistinguished,
    flipsRefused,
    flipsUnknown,
    flipsEquivalent,
    queryPassed,
    queryTotal,
    queryFailed,
    claimsHolds,
    claimsTotal,
    mutKilled,
    mutSurvived,
    mutOther,
    mutTotal,
    hasRequiredCompare,
    compareEqual,
    compareTotal,
    comparePrograms: comparePrograms.size,
    comparedPrograms: comparedPrograms.size,
    optionalDifferences,
    optionalInconclusive,
    optionalInapplicable,
    skippedRows,
    assumedTotals,
    lockParseError,
  };

  return { ...base, blockers: deriveBlockers(base) };
}

function readKrsPin(): string {
  const cargo = parseToml(readFileSync(join(workspaceDir, "Cargo.toml"), "utf8")) as any;
  return String(cargo.workspace?.dependencies?.k?.rev ?? "unknown").slice(0, 10);
}

function readGitHead(): string {
  const r = Bun.spawnSync(["git", "rev-parse", "--short", "HEAD"], { cwd: repoRoot });
  return r.exitCode === 0 ? r.stdout.toString().trim() : "unknown";
}

function esc(s: unknown): string {
  return String(s).replace(/[&<>"']/g, (c) =>
    ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" })[c]!,
  );
}

function scoreTone(pct: number | null): "pass" | "avg" | "fail" | "na" {
  if (pct === null) return "na";
  if (pct >= 90) return "pass";
  if (pct >= 50) return "avg";
  return "fail";
}

function heroGauge(pct: number, title: string, detail: string): string {
  const clamped = Math.max(0, Math.min(100, pct >= 100 ? 100 : Math.floor(pct)));
  const tone = scoreTone(clamped);
  const r = 34;
  const c = 2 * Math.PI * r;
  const offset = c * (1 - clamped / 100);
  return `<div class="gauge ${tone}">
    <div class="ring-wrap">
      <svg viewBox="0 0 84 84" class="ring" aria-hidden="true">
        <circle class="ring-bg" cx="42" cy="42" r="${r}" />
        <circle class="ring-fg" cx="42" cy="42" r="${r}" stroke-dasharray="${c.toFixed(2)}" stroke-dashoffset="${offset.toFixed(2)}" />
      </svg>
      <span class="ring-val">${clamped}</span>
    </div>
    <div class="gauge-title">${esc(title)}</div>
    <div class="gauge-sub">${esc(detail)}</div>
  </div>`;
}

function miniGauge(pct: number | null, sub: string, titleAttr: string): string {
  if (pct === null) {
    return `<span class="na-cell" title="${esc(titleAttr)}">${esc(sub || "—")}</span>`;
  }
  const clamped = Math.max(0, Math.min(100, pct >= 100 ? 100 : Math.floor(pct)));
  const tone = scoreTone(clamped);
  const r = 8.5;
  const c = 2 * Math.PI * r;
  const offset = c * (1 - clamped / 100);
  const subHtml = sub ? `<div class="sub">${esc(sub)}</div>` : "";
  return `<div class="mini-wrap" title="${esc(titleAttr)}">
    <span class="mini-row ${tone}">
      <svg viewBox="0 0 22 22" class="mini-ring" aria-hidden="true">
        <circle class="ring-bg" cx="11" cy="11" r="${r}" />
        <circle class="ring-fg" cx="11" cy="11" r="${r}" stroke-dasharray="${c.toFixed(2)}" stroke-dashoffset="${offset.toFixed(2)}" />
      </svg>
      <span class="mini-pct">${clamped}%</span>
    </span>
    ${subHtml}
  </div>`;
}

function renderCoverageCell(r: CorpusRow): string {
  if (!r.hasCoverage || r.rulesOpen === null) {
    return miniGauge(null, "unlocked", "Coverage not yet locked in kink.lock");
  }
  const total = Math.max(r.defRules, r.rulesOpen + r.rulesWaived);
  const covered = total - r.rulesOpen - r.rulesWaived;
  const pct = total > 0 ? (covered / total) * 100 : 100;
  const sub =
    r.rulesOpen === 0
      ? "0 open"
      : r.ownRulesOpen === 0
        ? `0 own · ${r.sharedRulesOpen} shared`
        : `${r.ownRulesOpen} own · ${r.sharedRulesOpen} shared`;
  const title = `Rules covered: ${covered}/${total} (${r.rulesOpen} open: ${r.ownRulesOpen} own, ${r.sharedRulesOpen} shared; reqs open: ${r.reqsOpen ?? 0}; syntax open: ${r.syntaxOpen ?? 0}; parser prods open: ${r.parserProdOpen ?? 0})`;
  return miniGauge(pct, sub, title + ` · ${r.rulesWaived} waived · estimated from emitted rules`);
}

function renderFlipsCell(r: CorpusRow): string {
  if (!r.hasTier2 && r.flipsTotal === 0) {
    return miniGauge(null, "—", "Tier-2 condition flips not locked");
  }
  if (r.flipsTotal === 0) {
    return miniGauge(100, "0 flips", "0 condition flips in scope");
  }
  const killed = r.flipsDistinguished;
  const pct = (killed / r.flipsTotal) * 100;
  const parts: string[] = [];
  if (r.flipsUnreached > 0) parts.push(`${r.flipsUnreached} unr`);
  if (r.flipsUndistinguished > 0) parts.push(`${r.flipsUndistinguished} surv`);
  if (r.flipsRefused > 0) parts.push(r.pendingFlips > 0 ? `${r.flipsRefused} pend` : `${r.flipsRefused} ref`);
  if (r.flipsUnknown > 0) parts.push(`${r.flipsUnknown} unk`);
  if (r.flipsWaived > 0) parts.push(`${r.flipsWaived} waived`);
  if (r.flipsEquivalent > 0) parts.push(`${r.flipsEquivalent} equiv`);
  const sub = parts.length > 0 ? parts.join(" · ") : `${r.flipsTotal} flips`;
  const title = `Tier-2 flips: ${killed}/${r.flipsTotal} distinguished (unreached: ${r.flipsUnreached}, undistinguished: ${r.flipsUndistinguished}, refused/pending: ${r.flipsRefused}, unknown: ${r.flipsUnknown})`;
  return miniGauge(pct, sub, title);
}

function renderQueryCell(r: CorpusRow): string {
  if (r.queryTotal === 0) {
    const label = r.patterns > 0 ? `unlocked (${r.patterns})` : "—";
    return miniGauge(null, label, r.patterns > 0 ? `${r.patterns} authored patterns not yet locked` : "No patterns");
  }
  const pct =
    r.claimsTotal > 0
      ? Math.min((r.queryPassed / r.queryTotal) * 100, (r.claimsHolds / r.claimsTotal) * 100)
      : (r.queryPassed / r.queryTotal) * 100;
  const sub =
    r.claimsTotal > 0
      ? r.claimsHolds < r.claimsTotal
        ? `${r.claimsHolds}/${r.claimsTotal} clm`
        : `${r.claimsHolds} claims`
      : `${r.queryTotal} pats`;
  const title = `Patterns passing: ${r.queryPassed}/${r.queryTotal}; per-program claims holding: ${r.claimsHolds}/${r.claimsTotal}`;
  return miniGauge(pct, sub, title);
}

function renderMutCell(r: CorpusRow): string {
  if (r.mutTotal === 0) {
    const label = r.mutations > 0 ? `unlocked (${r.mutations})` : "—";
    return miniGauge(null, label, r.mutations > 0 ? `${r.mutations} authored mutations not yet locked` : "No mutations");
  }
  const pct = (r.mutKilled / r.mutTotal) * 100;
  const sub = r.mutSurvived > 0 ? `${r.mutSurvived} surv` : `${r.mutTotal} muts`;
  const title = `Authored mutations killed: ${r.mutKilled}/${r.mutTotal} (survived: ${r.mutSurvived}, other: ${r.mutOther})`;
  return miniGauge(pct, sub, title);
}

function renderCompareCell(r: CorpusRow): string {
  if (!r.comparePrograms) return miniGauge(null, "—", "No comparison rows recorded");
  const pct = r.compareTotal ? (r.compareEqual / r.compareTotal) * 100 : null;
  const scope = `${r.comparedPrograms}/${r.comparePrograms} programs`;
  const title = `${scope} with a required verdict or check · ${r.compareEqual}/${r.compareTotal} required rows agree · ${r.optionalDifferences} optional differences · ${r.optionalInconclusive} optional inconclusive · ${r.optionalInapplicable} optional inapplicable · ${r.skippedRows} rows marked not-compared`;
  return miniGauge(pct, scope, title);
}

function renderBlockersCell(r: CorpusRow): string {
  if (r.blockers.length === 0) {
    return `<span class="badge clean">No blockers</span>`;
  }
  return r.blockers
    .map(
      (b) =>
        `<div class="blocker-row"><span class="badge ${b.kind}">${esc(b.label)}</span> <span class="blocker-detail">${esc(b.detail)}</span></div>`,
    )
    .join("");
}

function rowTags(r: CorpusRow): string {
  const tags: string[] = [];
  if (r.path.startsWith("starstream-interleaving-krs/")) tags.push("interleaving");
  else if (r.path.startsWith("starstream-ledger-krs/")) tags.push("ledger");
  else tags.push("frontend");

  if (r.blockers.length === 0) tags.push("clean");
  else tags.push("blocked");

  if (r.blockers.some((b) => b.kind === "prompt")) tags.push("prompt-blocked");
  if (r.blockers.some((b) => b.kind === "decision" || b.kind === "parked")) tags.push("decision-parked");
  return tags.join(" ");
}

function renderHtml(rows: CorpusRow[], krsPin: string, gitHead: string): string {
  const sum = (fn: (r: CorpusRow) => number) => rows.reduce((a, r) => a + fn(r), 0);
  const lockedCount = rows.filter((r) => r.locked).length;
  const covRows = rows.filter((r) => r.hasCoverage && r.rulesOpen !== null);
  const ownZeroOpenCount = covRows.filter((r) => r.ownRulesOpen === 0).length;
  const ownCovPct = covRows.length > 0 ? (ownZeroOpenCount / covRows.length) * 100 : 0;

  const totalFlipsDist = sum((r) => r.flipsDistinguished);
  const totalFlipsReached = sum(
    (r) =>
      r.flipsDistinguished +
      r.flipsWaived +
      r.flipsEquivalent +
      r.flipsUndistinguished +
      r.flipsUnknown +
      Math.max(0, r.flipsRefused - r.pendingFlips),
  );
  const totalFlipsAll = sum((r) => r.flipsTotal);
  const flipsReachedPct = totalFlipsReached > 0 ? (totalFlipsDist / totalFlipsReached) * 100 : 100;

  const totalQueryPassed = sum((r) => r.queryPassed);
  const totalQueryLocked = sum((r) => r.queryTotal);
  const totalClaimsHolds = sum((r) => r.claimsHolds);
  const totalClaims = sum((r) => r.claimsTotal);
  const queryPct = totalQueryLocked > 0 ? (totalQueryPassed / totalQueryLocked) * 100 : 0;

  const totalMutKilled = sum((r) => r.mutKilled);
  const totalMutLocked = sum((r) => r.mutTotal);
  const totalMutAuthored = sum((r) => r.mutations);
  const mutPct = totalMutLocked > 0 ? (totalMutKilled / totalMutLocked) * 100 : 0;

  const totalCompareEq = sum((r) => r.compareEqual);
  const totalCompare = sum((r) => r.compareTotal);
  const comparePct = totalCompare > 0 ? (totalCompareEq / totalCompare) * 100 : 100;

  const lockedPct = rows.length > 0 ? (lockedCount / rows.length) * 100 : 0;

  const totalCases = sum((r) => r.cases);
  const totalPatterns = sum((r) => r.patterns);
  const totalDefMb = (sum((r) => r.defKb ?? 0) / 1024).toFixed(1);
  const totalAssumed = sum((r) => r.assumedTotals);
  const cleanCount = rows.filter((r) => r.blockers.length === 0).length;
  const blockedCount = rows.length - cleanCount;

  const trs = rows
    .map((r) => {
      const def = r.defKb !== null ? `${r.defKb} KB` : "missing";
      const assumedSuffix = r.assumedTotals > 0 ? ` · ${r.assumedTotals} assumed` : "";
      return `<tr data-tags="${esc(rowTags(r))}">
        <td><code>${esc(r.path)}</code><div class="sub"><code>${esc(r.spec)}</code> · ${r.cases} cases · ${esc(def)}${esc(assumedSuffix)}</div></td>
        <td>${renderCoverageCell(r)}</td>
        <td>${renderFlipsCell(r)}</td>
        <td>${renderQueryCell(r)}</td>
        <td>${renderMutCell(r)}</td>
        <td>${renderCompareCell(r)}</td>
        <td class="blocker-col">${renderBlockersCell(r)}</td>
      </tr>`;
    })
    .join("\n");

  return `<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Starstream KRS &amp; KINK · Live Corpus Status</title>
<style>
  :root {
    --paper:#f6f5ef; --white:#fffefa; --ink:#1e2927; --muted:#5a6863; --line:#dce1d8; --dark:#18342c;
    --pass:#0c8a4b; --pass-ring:#0cce6b; --pass-bg:#e5f7ed;
    --avg:#9c5c00; --avg-ring:#ffa400; --avg-bg:#fff4de;
    --fail:#b42318; --fail-ring:#ff4e42; --fail-bg:#fdecec;
    --blue:#274c77; --blue-bg:#e7eff8;
    --purple:#5b3a8c; --purple-bg:#f0eafc;
  }
  * { box-sizing:border-box; }
  body { margin:0; background:var(--paper); color:var(--ink); font:15px/1.5 system-ui, -apple-system, sans-serif; }
  .wrap { width:min(1320px, calc(100% - 40px)); margin:auto; padding:28px 0 56px; }
  h1 { margin:0; color:var(--dark); letter-spacing:-.04em; font-size:clamp(1.8rem, 4vw, 2.5rem); }
  .meta { margin-top:6px; font:.8rem/1.5 ui-monospace, monospace; color:var(--muted); }
  .nav { margin-top:12px; display:flex; gap:18px; flex-wrap:wrap; font-size:.87rem; }
  a { color:var(--pass); text-underline-offset:3px; font-weight:550; }

  .gauges {
    display:grid;
    grid-template-columns:repeat(auto-fit, minmax(175px, 1fr));
    gap:14px;
    margin:24px 0 22px;
    background:var(--white);
    border:1px solid var(--line);
    border-radius:16px;
    padding:22px 16px;
  }
  .gauge { text-align:center; display:flex; flex-direction:column; align-items:center; }
  .ring-wrap { position:relative; width:84px; height:84px; }
  .ring { width:84px; height:84px; transform:rotate(-90deg); }
  .ring-bg { fill:none; stroke-width:7; }
  .ring-fg { fill:none; stroke-width:7; stroke-linecap:round; }
  .gauge.pass .ring-bg { stroke:var(--pass-bg); }
  .gauge.pass .ring-fg { stroke:var(--pass-ring); }
  .gauge.pass .ring-val { color:var(--pass); }
  .gauge.avg .ring-bg { stroke:var(--avg-bg); }
  .gauge.avg .ring-fg { stroke:var(--avg-ring); }
  .gauge.avg .ring-val { color:var(--avg); }
  .gauge.fail .ring-bg { stroke:var(--fail-bg); }
  .gauge.fail .ring-fg { stroke:var(--fail-ring); }
  .gauge.fail .ring-val { color:var(--fail); }
  .ring-val {
    position:absolute; inset:0; display:grid; place-items:center;
    font:750 1.45rem/1 ui-monospace, SFMono-Regular, Menlo, monospace;
    letter-spacing:-.04em;
  }
  .gauge-title { margin-top:10px; font-weight:700; font-size:.88rem; color:var(--dark); }
  .gauge-sub { margin-top:3px; font-size:.74rem; color:var(--muted); line-height:1.35; max-width:22ch; }

  .legend {
    display:flex; gap:18px; flex-wrap:wrap; align-items:center; justify-content:space-between;
    margin-bottom:12px;
  }
  .controls { display:flex; gap:8px; flex-wrap:wrap; }
  .controls button {
    cursor:pointer; border:1px solid var(--line); background:var(--white); color:var(--muted);
    padding:6px 12px; border-radius:8px; font:600 .8rem/1.2 system-ui, sans-serif;
  }
  .controls button[aria-pressed="true"], .controls button:hover {
    background:var(--dark); color:var(--white); border-color:var(--dark);
  }
  .scale { font-size:.76rem; color:var(--muted); display:flex; gap:12px; align-items:center; }
  .dot { display:inline-block; width:9px; height:9px; border-radius:50%; margin-right:4px; vertical-align:-1px; }
  .dot.pass { background:var(--pass-ring); }
  .dot.avg { background:var(--avg-ring); }
  .dot.fail { background:var(--fail-ring); }

  .table-wrap { overflow-x:auto; background:var(--white); border:1px solid var(--line); border-radius:14px; }
  table { width:100%; border-collapse:collapse; font-size:.84rem; }
  th, td { padding:10px 10px; border-bottom:1px solid var(--line); text-align:left; vertical-align:middle; }
  thead th { background:#edf2ec; color:var(--dark); font-size:.73rem; text-transform:uppercase; letter-spacing:.04em; white-space:nowrap; }
  tbody tr:last-child td { border-bottom:0; }
  tbody tr:hover { background:#fafcf9; }
  code { font:.83em ui-monospace, monospace; }
  .sub { font-size:.72rem; color:var(--muted); margin-top:2px; font-family:ui-monospace, monospace; white-space:nowrap; }

  .mini-wrap { display:flex; flex-direction:column; align-items:flex-start; }
  .mini-row { display:inline-flex; align-items:center; gap:6px; font:700 .8rem/1 ui-monospace, monospace; }
  .mini-ring { width:22px; height:22px; transform:rotate(-90deg); flex:none; }
  .mini-ring .ring-bg { stroke-width:3; }
  .mini-ring .ring-fg { stroke-width:3; }
  .mini-row.pass .ring-bg { stroke:var(--pass-bg); }
  .mini-row.pass .ring-fg { stroke:var(--pass-ring); }
  .mini-row.pass .mini-pct { color:var(--pass); }
  .mini-row.avg .ring-bg { stroke:var(--avg-bg); }
  .mini-row.avg .ring-fg { stroke:var(--avg-ring); }
  .mini-row.avg .mini-pct { color:var(--avg); }
  .mini-row.fail .ring-bg { stroke:var(--fail-bg); }
  .mini-row.fail .ring-fg { stroke:var(--fail-ring); }
  .mini-row.fail .mini-pct { color:var(--fail); }
  .na-cell { color:var(--muted); font:600 .76rem/1 ui-monospace, monospace; white-space:nowrap; }

  .blocker-col { min-width:250px; }
  .blocker-row { line-height:1.45; }
  .blocker-row + .blocker-row { margin-top:4px; }
  .blocker-detail { font-size:.76rem; color:var(--muted); }
  .badge {
    display:inline-block; padding:2px 7px; border-radius:999px;
    font:700 .7rem/1.3 system-ui, sans-serif; white-space:nowrap;
  }
  .badge.clean { background:var(--pass-bg); color:var(--pass); }
  .badge.prompt { background:var(--blue-bg); color:var(--blue); }
  .badge.pending { background:var(--avg-bg); color:var(--avg); }
  .badge.decision { background:var(--fail-bg); color:var(--fail); }
  .badge.parked { background:var(--purple-bg); color:var(--purple); }
</style>
</head>
<body>
<main class="wrap">
  <h1>Starstream KRS &amp; KINK · Live Corpus Status</h1>
  <div class="meta">HEAD <code>${esc(gitHead)}</code> · k-rust <code>${esc(krsPin)}</code> · ${rows.length} canonical corpora · ${totalCases.toLocaleString()} cases · ${totalDefMb} MB emitted K · ${totalAssumed} declared assumed totals · generated by <code>bun status.ts</code></div>
  <div class="nav">
    <a href="architecture.html">Architecture map</a>
  </div>

  <div class="gauges" aria-label="Overall Lighthouse scores">
    ${heroGauge(ownCovPct, "Own-Module Rules", `${ownZeroOpenCount} of ${covRows.length} cov-locked at 0 own open`)}
    ${heroGauge(flipsReachedPct, "Reached Tier-2 Flips", `${totalFlipsDist} of ${totalFlipsReached} reached (${totalFlipsAll} total)`)}
    ${heroGauge(queryPct, "Locked Queries", `${totalClaimsHolds}/${totalClaims} claims · ${totalQueryLocked}/${totalPatterns} pats locked`)}
    ${heroGauge(mutPct, "Locked Mutations", totalMutLocked > totalMutAuthored ? `${totalMutKilled}/${totalMutLocked} killed (${totalMutAuthored} authored + ${totalMutLocked - totalMutAuthored} gen)` : `${totalMutKilled}/${totalMutLocked} killed · ${totalMutAuthored} authored`)}
    ${heroGauge(comparePct, "Required Comparisons", `${totalCompareEq} of ${totalCompare} equal`)}
    ${heroGauge(lockedPct, "Corpora Locked", `${lockedCount} of ${rows.length} have kink.lock`)}
  </div>

  <div class="legend">
    <div class="controls" role="group" aria-label="Filter corpora">
      <button type="button" data-filter="all" aria-pressed="true">All (${rows.length})</button>
      <button type="button" data-filter="clean">No blockers (${cleanCount})</button>
      <button type="button" data-filter="blocked">Blocked / Parked (${blockedCount})</button>
      <button type="button" data-filter="decision-parked">Decision / Parked</button>
      <button type="button" data-filter="interleaving">Interleaving</button>
      <button type="button" data-filter="ledger">Ledger</button>
      <button type="button" data-filter="frontend">Frontend / Runtime</button>
    </div>
    <div class="scale">
      <span><span class="dot pass"></span>90–100%</span>
      <span><span class="dot avg"></span>50–89%</span>
      <span><span class="dot fail"></span>0–49%</span>
    </div>
  </div>

  <div class="table-wrap">
    <table id="status-table">
      <thead>
        <tr>
          <th>Corpus &amp; Definition</th>
          <th>Rule Cov</th>
          <th>Tier-2 Flips</th>
          <th>Queries</th>
          <th>Mutations</th>
          <th>Compare</th>
          <th>Status / Blocker</th>
        </tr>
      </thead>
      <tbody>
        ${trs}
      </tbody>
    </table>
  </div>
</main>
<script>
  const buttons = document.querySelectorAll('.controls button[data-filter]');
  const rows = document.querySelectorAll('#status-table tbody tr');
  buttons.forEach(btn => {
    btn.addEventListener('click', () => {
      const f = btn.dataset.filter;
      buttons.forEach(b => b.setAttribute('aria-pressed', String(b === btn)));
      rows.forEach(r => {
        const tags = (r.dataset.tags || '').split(/\\s+/);
        r.hidden = f !== 'all' && !tags.includes(f);
      });
    });
  });
</script>
</body>
</html>
`;
}

function updateArchitectureIndex(rows: CorpusRow[]) {
  const archPath = join(workspaceDir, "docs", "architecture.html");
  if (!existsSync(archPath)) return;
  const startMarker = "<!-- kink-corpus-index:start -->";
  const endMarker = "<!-- kink-corpus-index:end -->";
  const current = readFileSync(archPath, "utf8");
  const s = current.indexOf(startMarker);
  const e = current.indexOf(endMarker);
  if (s === -1 || e === -1 || e <= s) return;
  const byGroup = new Map<string, CorpusRow[]>();
  for (const r of rows) {
    const list = byGroup.get(r.crateGroup) ?? [];
    list.push(r);
    byGroup.set(r.crateGroup, list);
  }
  const sections = [...byGroup.entries()].map(([group, list]) => {
    const items = list
      .map((r) => {
        const href = r.path.startsWith("starstream-krs/")
          ? `../${r.path.slice("starstream-krs/".length)}/FLOW.toml`
          : `../../${r.path}/FLOW.toml`;
        return `<li><a href="${esc(href)}">${esc(r.path)}</a> (<code>${esc(r.spec)}</code> · ${r.cases} cases)</li>`;
      })
      .join("");
    return `<details open><summary><code>${esc(group)}</code> · ${list.length} canonical ${list.length === 1 ? "manifest" : "manifests"}</summary><ul>${items}</ul></details>`;
  });
  const block = `${startMarker}\n<p><strong>${rows.length} canonical KINK manifests</strong> (1 per live runnable KRS definition). <a href="progress.html">Live corpus status</a></p>\n${sections.join("\n")}\n${endMarker}`;
  const next = current.slice(0, s) + block + current.slice(e + endMarker.length);
  if (next !== current) writeFileSync(archPath, next);
}

const rows = findFlows(semanticsDir).map(parseCorpus);
const krsPin = readKrsPin();
const gitHead = readGitHead();
const html = renderHtml(rows, krsPin, gitHead);
writeFileSync(outHtml, html);
updateArchitectureIndex(rows);

console.log(`Starstream KRS/KINK live status (HEAD ${gitHead}, k-rust ${krsPin})`);
console.log(
  `${"Corpus".padEnd(54)} RuleCov  Flips  Query  Mut    Cmp    Blocker`,
);
for (const r of rows) {
  const fmtPct = (num: number, den: number) =>
    num >= den ? "100%" : `${Math.floor((num / den) * 100)}%`;
  const rPct = r.hasCoverage && r.rulesOpen !== null
    ? fmtPct(Math.max(0, r.defRules - r.rulesOpen - r.rulesWaived), Math.max(1, r.defRules, r.rulesOpen + r.rulesWaived))
    : "-";
  const fPct = r.flipsTotal > 0
    ? fmtPct(r.flipsDistinguished, r.flipsTotal)
    : "-";
  const qPct = r.queryTotal > 0
    ? r.claimsTotal > 0
      ? `${Math.floor(Math.min((r.queryPassed / r.queryTotal) * 100, (r.claimsHolds / r.claimsTotal) * 100))}%`
      : fmtPct(r.queryPassed, r.queryTotal)
    : "-";
  const mPct = r.mutTotal > 0 ? fmtPct(r.mutKilled, r.mutTotal) : "-";
  const cPct = r.compareTotal > 0 ? fmtPct(r.compareEqual, r.compareTotal) : "-";
  const blk = r.blockers.length > 0 ? r.blockers.map((b) => b.label).join(", ") : "No blockers";
  console.log(
    `${r.path.padEnd(54)} ${rPct.padStart(6)}  ${fPct.padStart(5)}  ${qPct.padStart(5)}  ${mPct.padStart(5)}  ${cPct.padStart(5)}  ${blk}`,
  );
}
console.log(`\nWrote ${relative(repoRoot, outHtml)} (${(html.length / 1024).toFixed(1)} KB)`);
