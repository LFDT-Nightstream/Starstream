import { join } from "node:path";

type Diagnostic = {
  id: string;
  kind?: string;
  exclusion?: string;
  evidence?: { case: string; reason: string };
};
type Check = {
  check: string;
  program: string;
  required: boolean;
  verdict: string;
  classes: {
    subjects: string[];
    value?: { accepts?: { cells?: { diagnostic?: string } } };
  }[];
  beside: { subject: string; reason: string; detail?: string }[];
};

const [staticReport, ledgerReport, tokenReport, ...extra] = Bun.argv.slice(2);
if (!staticReport || extra.length) {
  throw new Error("Usage: bun report.ts <static-compare.json> [ledger-runtime-compare.json [token-runtime-compare.json]]");
}

async function requiredChecks(file: string, manifest: string, comparison: string): Promise<Check[]> {
  const [flow, report] = await Promise.all([
    Bun.file(join(import.meta.dir, manifest)).text().then((text) => Bun.TOML.parse(text) as { program: { id: string }[] }),
    Bun.file(file).json() as Promise<{ checks: Check[] }>,
  ]);
  const expected = new Set(flow.program.map(({ id }) => id));
  const checks = report.checks.filter(({ check, required }) => check === comparison && required);
  if (checks.length !== expected.size || new Set(checks.map(({ program }) => program)).symmetricDifference(expected).size) {
    throw new Error(`${file} does not cover the required checks in ${manifest}`);
  }
  return checks;
}

const [inventory, staticChecks, ledgerChecks, tokenChecks] = await Promise.all([
  Bun.file(join(import.meta.dir, "../../../docs/compiler-diagnostic-inventory.toml"))
    .text().then((text) => Bun.TOML.parse(text) as { baseline: string; diagnostic: Diagnostic[] }),
  requiredChecks(staticReport, "FLOW.toml", "static-diagnostic-family"),
  ledgerReport ? requiredChecks(ledgerReport, "../ledger-runtime/FLOW.toml", "ledger-diagnostic-family") : [],
  tokenReport ? requiredChecks(tokenReport, "../token-runtime/FLOW.toml", "token-diagnostic-family") : [],
]);
const checks = [...staticChecks, ...ledgerChecks, ...tokenChecks];

const verified = new Map<string, Set<string>>();
const inconclusive = [];
for (const row of checks) {
  const agreement = row.classes.find(({ subjects }) =>
    subjects.includes("krs-typechecker") && subjects.includes("native-typechecker"));
  const diagnostic = agreement?.value?.accepts?.cells?.diagnostic;
  if (row.verdict !== "holds" || !diagnostic) {
    const reason = row.beside.map(({ subject, reason }) => `${subject} ${reason}`).join(", ");
    inconclusive.push([row.program, row.verdict, reason]);
    continue;
  }
  for (const reason of diagnostic.split("|")) {
    const family = /^type:(E\d{4})(?::|$)/.exec(reason)?.[1];
    if (!family) continue;
    const witnesses = verified.get(family) ?? new Set<string>();
    witnesses.add(row.program);
    verified.set(family, witnesses);
  }
}

const families = inventory.diagnostic.filter(({ kind, exclusion }) => kind && !exclusion);
const exclusions = inventory.diagnostic.filter(({ kind, exclusion }) => kind && exclusion);
const covered = families.filter(({ id }) => verified.has(id.slice("type:".length)));
const contextual = inventory.diagnostic.filter(({ id, kind }) => id.startsWith("type:") && !kind);
console.log(`Starstream ${inventory.baseline}`);
console.log(`Independent diagnostic families ${covered.length}/${families.length} (${exclusions.length} unreachable declarations excluded)`);
console.log(`Direct comparison cases ${checks.length - inconclusive.length}/${checks.length} held with both checkers`);
console.log(`Contextual obligations in native snapshot inventory ${contextual.filter(({ evidence }) => evidence).length}/${contextual.length}`);
for (const { id, kind, evidence, exclusion } of [...families, ...exclusions]) {
  const witnesses = verified.get(id.slice("type:".length));
  const status = witnesses ? `compared (${[...witnesses].join(", ")})`
    : exclusion ? `excluded (${exclusion})`
    : evidence ? `native snapshot (${evidence.case})` : "open";
  console.log(`${id} ${kind} · ${status}`);
}
if (inconclusive.length > 0) {
  for (const [program, verdict, reason] of inconclusive) console.error(program, verdict, reason);
  process.exitCode = 1;
}
