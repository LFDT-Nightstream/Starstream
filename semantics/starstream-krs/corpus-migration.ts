// Run with Bun. The inventory reads the historical corpus directly from Git.
import { fileURLToPath } from "node:url";

const baseline = "fbb7afdb7f4597bd2aa3b813c3068d11c168d012";
const packagePath = "semantics/starstream-krs";
const corpusPath = `${packagePath}/kink`;
const workspace = fileURLToPath(new URL("../../", import.meta.url));

type Program = {
  id?: string;
  file?: string;
  files?: string;
  text?: string;
  variables?: Record<string, string>;
  inputs?: Record<string, unknown>;
  expect?: { rejected: string };
};

type Pattern = { id: string; programs: string[]; pattern: string };
type Verdict = {
  program: string;
  view: string;
  verdict: string;
  outcome: string;
  required: boolean;
};
type Lock = { compare: { verdict: Verdict[] } };
type HistoricalLock = Lock & { run: { mutation: { id: string; status: string; killer?: string }[] } };
type Stage = "syntax" | "check" | "interpret" | "emit-wasm" | "transaction";

function git(...args: string[]): string {
  const result = Bun.spawnSync(["git", ...args], { cwd: workspace, stderr: "pipe" });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  return result.stdout.toString();
}

function baselineToml<T>(file: string): T {
  return Bun.TOML.parse(git("show", `${baseline}:${corpusPath}/${file}`)) as T;
}

const artifactCells = new Set([
  "scriptExports", "externalContracts", "utxoExports", "utxoMethodExports",
  "resourceScriptSignatures", "recordTypes", "variantTypes", "tokenExports",
  "tokenMintExports", "tokenBurnExports",
]);
const resourceCells = new Set([
  "utxoDetails", "yieldIndex", "activeMethods", "storage", "multiUtxoOutputs",
  "tokenOperations", "tokenHolders", "tokenStorage", "tokenValues",
]);
const runtimeCells = new Set([...resourceCells, "events", "effectFrames", "blockHeightCalls", "nextSlot"]);

function classify(id: string, program: Program, verdict: Verdict, patterns: Pattern[], cells: Set<string>) {
  const stages: Stage[] = ["syntax"];
  if (program.expect?.rejected === "parse") return { stages, workstream: "parser-rejection" };
  stages.push("check");
  if (verdict.outcome === "rejected") {
    const codegenError = patterns.some(({ pattern }) => pattern.includes("codegen:"));
    if (codegenError) stages.push("emit-wasm");
    return { stages, workstream: codegenError ? "lowering-rejection" : "static-rejection" };
  }

  const inputs = program.inputs ?? {};
  const fixture = (program.file ?? id).split("/").at(-1) ?? id;
  const observesRuntime = [...cells].some((cell) => runtimeCells.has(cell));
  const compileOnly = !observesRuntime && patterns.some(({ pattern }) =>
    /<outcome>\s*"compiled"\s*<\/outcome>|<k>\s*#\s*compiled\s*<\/k>/.test(pattern)
  );
  if (!compileOnly) stages.push("interpret");
  if (compileOnly || [...cells].some((cell) => artifactCells.has(cell))) stages.push("emit-wasm");

  // These fixtures exercise the client-facing host and resource boundaries.
  const hostCase = "borrowed_utxo_source" in inputs
    || "replay_utxo_methods" in inputs
    || /#(?:host-mint-burn|host-load-burn|move-token-host-inputs|attach-any-host-inputs)$/.test(id)
    || cells.has("blockHeightCalls");
  if (hostCase) stages.push("transaction");

  let workstream = "bodies";
  if (compileOnly) workstream = "artifact-shape";
  else if (hostCase) workstream = "host-and-replay";
  else if (cells.has("effectFrames") || /^(effect[-_]|multiple-effect-abis)/.test(fixture)) workstream = "effects";
  else if (fixture.startsWith("token") || [...cells].some((cell) => cell.startsWith("token"))) workstream = "tokens";
  else if (["consume.star", "resume-once.star", "spent-handle.star", "suspend.star"].includes(fixture)
    || cells.has("yieldIndex") || cells.has("activeMethods") || "constructor_entry" in inputs) workstream = "utxos";
  else if (cells.has("events")) workstream = "events";
  else if ("dependency_path" in inputs) workstream = "modules";
  return { stages, workstream };
}

const { program: declarations } = baselineToml<{ program: Program[] }>("FLOW.toml");
const { pattern: expected } = baselineToml<{ pattern: Pattern[] }>("PATTERNS.toml");
const { compare: { verdict: historical }, run: { mutation: mutations } } =
  baselineToml<HistoricalLock>("kink.lock");
const tracked = git("ls-tree", "-r", "--name-only", baseline).trimEnd().split("\n");

const programs = new Map<string, { program: Program; manifestEntry: number }>();
function addProgram(id: string, program: Program, manifestEntry: number) {
  if (programs.has(id)) throw new Error(`Duplicate baseline case ${id}`);
  programs.set(id, { program, manifestEntry });
}

for (const [index, declaration] of declarations.entries()) {
  const manifestEntry = index + 1;
  if (declaration.files) {
    const glob = new Bun.Glob(declaration.files);
    const matches = tracked.filter((file) => glob.match(file));
    if (!matches.length) throw new Error(`No baseline files match ${declaration.files}`);
    for (const file of matches) addProgram(file, { ...declaration, file }, manifestEntry);
  } else {
    const id = declaration.id ?? declaration.file;
    if (!id) throw new Error("A baseline program has no ID");
    addProgram(id, declaration, manifestEntry);
  }
}

const ids = new Set(historical.map(({ program }) => program));
if (historical.length !== ids.size || programs.size !== ids.size ||
    [...programs.keys()].some((id) => !ids.has(id))) {
  throw new Error("Baseline manifest and comparison lock have different program IDs");
}

const patternsByProgram = new Map<string, Pattern[]>();
for (const pattern of expected) {
  for (const id of pattern.programs) {
    if (!ids.has(id)) throw new Error(`Pattern ${pattern.id} refers to unknown case ${id}`);
    const patterns = patternsByProgram.get(id) ?? [];
    patterns.push(pattern);
    patternsByProgram.set(id, patterns);
  }
}

const current = new Map<string, string[]>();
const syntaxLock = "syntax/kink/kink.lock";
const comparedSyntaxFiles = new Set<string>();
for (const path of ["integration/kink/kink.lock", syntaxLock, "typecheck/acceptance-kink/kink.lock", "typecheck/kink/kink.lock", "typecheck/diagnostics-kink/kink.lock"]) {
  const file = Bun.file(new URL(path, import.meta.url));
  if (!(await file.exists())) continue;
  const lock = Bun.TOML.parse(await file.text()) as Lock;
  for (const row of lock.compare.verdict) {
    if (row.required && row.verdict === "equal") {
      const matches = current.get(row.program) ?? [];
      matches.push(`${path}:${row.view}`);
      current.set(row.program, matches);
      if (path === syntaxLock) comparedSyntaxFiles.add(row.program);
    }
  }
}

const cases = historical.map((verdict) => {
  const id = verdict.program;
  const { program, manifestEntry } = programs.get(id)!;
  const patterns = patternsByProgram.get(id) ?? [];
  const cells = new Set(patterns.flatMap(({ pattern }) =>
    Array.from(pattern.matchAll(/<([a-zA-Z][a-zA-Z0-9]*)>/g), (match) => match[1])
  ));
  const inputFiles = Object.values(program.inputs ?? {}).flatMap((value) => {
    if (typeof value !== "object" || value === null || !("$file" in value)) return [];
    return typeof value.$file === "string" ? [value.$file] : [];
  });
  return {
    id,
    file: program.file,
    manifestEntry,
    variableNames: Object.keys(program.variables ?? {}),
    inputNames: Object.keys(program.inputs ?? {}),
    inputFiles,
    syntaxComparisonsWithSamePath: [program.file, ...inputFiles]
      .filter((path): path is string => path !== undefined && comparedSyntaxFiles.has(path)),
    baselineOutcome: verdict.outcome,
    comparisonsWithSameId: current.get(id) ?? [],
    ...classify(id, program, verdict, patterns, cells),
    patterns: patterns.map(({ id, pattern }) => ({ id, pattern })),
  };
});

const workstreams = [...Map.groupBy(cases, ({ workstream }) => workstream)]
  .sort(([left], [right]) => left.localeCompare(right))
  .map(([workstream, entries]) => ({
    workstream,
    historical: entries.length,
    sameId: entries.filter(({ comparisonsWithSameId }) => comparisonsWithSameId.length > 0).length,
  }));
const syntaxFixtures = [...new Set(cases.flatMap(({ file, inputFiles }) =>
  [file, ...inputFiles].filter((path): path is string => !!path?.endsWith(".star"))
))].sort();
const args = Bun.argv.slice(2);
if (args[0] === "--json") {
  console.log(JSON.stringify({
    baseline,
    manifest: `${corpusPath}/FLOW.toml`,
    baselinePatterns: expected.length,
    workstreams,
    syntaxFixtures,
    mutations,
    cases,
  }, null, 2));
} else if (args[0] === "--workstream" && args.length === 2) {
  const selected = cases.filter(({ workstream }) => workstream === args[1]);
  if (!selected.length) throw new Error(`Unknown workstream: ${args[1]}`);
  for (const { id, stages } of selected) console.log(`${id}\t${stages.join(",")}`);
} else if (!args.length) {
  console.log(`Baseline ${baseline}: ${cases.length} cases, ${expected.length} explicit patterns, ${mutations.length} mutations`);
  console.log(`Distinct source files for syntax: ${syntaxFixtures.length}`);
  console.log(`Current comparisons with the same case ID: ${cases.filter((entry) => entry.comparisonsWithSameId.length).length}`);
  console.log("Workstream\tHistorical\tSame case ID\tNo same-ID comparison");
  for (const { workstream, historical, sameId } of workstreams) {
    console.log(`${workstream}\t${historical}\t${sameId}\t${historical - sameId}`);
  }
} else {
  throw new Error("Usage: bun corpus-migration.ts [--json | --workstream NAME]");
}
