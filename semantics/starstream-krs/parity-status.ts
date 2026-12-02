import { join, resolve } from "node:path";
import { parseArgs } from "node:util";

type Obligation = {
  id: string;
  phase: string;
  status: string;
  evidence?: string[];
  upstream_tests?: string[];
  historical_evidence?: string[];
};
type Inventory = {
  baseline: { starstream: string; k_rust: string };
  corpora: Record<string, string>;
  historical_corpora: Record<string, string>;
  obligation: Obligation[];
};
type Roadmap = { measurement: { statuses: string[] }; milestone: { id: string }[] };
type Assertions = { suite: { path: string; tests: { name: string; evidence: string[] }[] }[] };
type Lock = { compare: { verdict: { program: string; view: string; required: boolean; verdict: string }[] } };

const docs = join(import.meta.dir, "docs");
const repository = resolve(import.meta.dir, "../..");

async function readToml<T>(path: string): Promise<T> {
  return Bun.TOML.parse(await Bun.file(path).text()) as T;
}

async function loadWitnesses(corpora: Record<string, string>) {
  const entries = await Promise.all(Object.entries(corpora).map(async ([corpus, path]) => {
    const lock = await readToml<Lock>(join(repository, path));
    return [corpus, lock.compare.verdict.filter((row) => row.required && row.verdict === "equal")] as const;
  }));
  return new Map(entries);
}

function indexPrograms(witnesses: Awaited<ReturnType<typeof loadWitnesses>>) {
  return new Map([...witnesses].map(([corpus, rows]) => [corpus, new Set(rows.map((row) => row.program))]));
}

function hasWitness(witnesses: Map<string, Set<string>>, reference: string): boolean {
  const delimiter = reference.indexOf(":");
  if (delimiter < 0) return false;
  return witnesses.get(reference.slice(0, delimiter))?.has(reference.slice(delimiter + 1)) ?? false;
}

const { values } = parseArgs({
  options: { "missing-historical": { type: "boolean" }, help: { type: "boolean", short: "h" } },
});
if (values.help) {
  console.log("Usage: bun parity-status.ts [--missing-historical]");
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
const witnesses = indexPrograms(currentRows);
const historical = indexPrograms(historicalRows);
const currentExecution = currentRows.get("execution");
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

for (const row of inventory.obligation) {
  const { id, phase, status, evidence = [], upstream_tests: selectors = [], historical_evidence: archived = [] } = row;
  if (seen.has(id) || !phases.has(phase) || !statuses.includes(status)) {
    throw new Error(`Invalid obligation ${id} (${phase}, ${status})`);
  }
  seen.add(id);

  for (const reference of evidence) {
    if (!hasWitness(witnesses, reference)) throw new Error(`${id} has no matching locked comparison for ${reference}`);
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
  const executionWitness = evidence.some((reference) => !reference.startsWith("diagnostics:")) || selectors.length > 0;
  if (status === "verified" && !executionWitness) throw new Error(`${id} needs an independent KRS witness`);

  const counts = totals.get(phase) ?? new Map<string, number>();
  counts.set(status, (counts.get(status) ?? 0) + 1);
  totals.set(phase, counts);
  if (status === "uncovered" && archived.length) {
    uncoveredWithHistory.set(phase, (uncoveredWithHistory.get(phase) ?? 0) + 1);
  }
}

const { baseline } = inventory;
console.log(`Starstream ${baseline.starstream.slice(0, 12)} · k-rust ${baseline.k_rust.slice(0, 12)}`);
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
