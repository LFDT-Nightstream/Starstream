import { join, resolve } from "node:path";
import { parseArgs } from "node:util";

type Diagnostic = {
  id: string;
  kind?: string;
  variant?: string;
  template?: string;
  upstream?: string;
  upstream_test?: string;
  parser_template?: string;
  exclusion?: string;
  evidence?: { case: string; reason: string };
  parse_parity?: string;
  current_parse_parity?: string;
  parity_limit?: string;
  message_contains?: string;
};
type Source = { $file: string };
type DiagnosticCase = { id: string; inputs: { source: Source; fixture_sources?: Source[] } };
type ExecutionCase = { id: string; file: string; expect?: { rejected?: string } };
type Verdict = {
  program: string;
  view: string;
  required: boolean;
  verdict: string;
  outcome?: string;
  refused?: unknown;
};
type Lock = { compare: { verdict: Verdict[] } };
type Snapshot = { answer: string; refused?: { end: string; reason: string }; message: string };

const corpus = import.meta.dir;
const workspace = resolve(corpus, "../..");
const repo = resolve(workspace, "../..");
const executionCorpus = join(workspace, "integration", "kink");

function requireEvidence(condition: unknown, message: string): asserts condition {
  if (!condition) throw new Error(message);
}

async function readToml<T>(path: string): Promise<T> {
  return Bun.TOML.parse(await Bun.file(path).text()) as T;
}

function enumVariants(source: string, name: string): Set<string> {
  const body = source.split(`pub enum ${name} {`)[1]?.split("\n}")[0];
  requireEvidence(body !== undefined, `Could not find ${name} in the native Rust source`);
  return new Set([...body.matchAll(/^    (\w+)(?: \{|\(.*\),|,)$/gm)].map((match) => match[1]));
}

function checkTemplates(
  diagnostics: Diagnostic[], phase: string, source: string, file: string, sitePattern: string,
) {
  const sites = [...source.matchAll(new RegExp(sitePattern, "g"))];
  const templates = [...source.matchAll(new RegExp(sitePattern + '\\s*[^"]*"((?:\\\\.|[^"\\\\])*)"', "g"))];
  requireEvidence(sites.length === templates.length, `${file}: diagnostic site has no direct template`);
  const declared = new Set(templates.map((match) => JSON.parse(`"${match[1]}"`) as string));
  const recorded = new Set(diagnostics.filter(({ id }) => id.startsWith(`${phase}:`)).map(({ template }) => template));
  const difference = declared.symmetricDifference(recorded);
  requireEvidence(!difference.size, `${file}: diagnostic templates differ: ${[...difference].join(", ")}`);
}

// KINK gives structured results. The native Rust source inventory separately
// checks coverage of compiler declarations and diagnostic construction sites.
async function checkNativeInventory(diagnostics: Diagnostic[]): Promise<Map<string, string>> {
  const errorsPath = "starstream-compiler/src/typecheck/errors.rs";
  const codegenPath = "starstream-to-wasm/src/lib.rs";
  const componentPath = "starstream-to-wasm/src/linker.rs";
  const graphPath = "starstream-compiler/src/module_graph.rs";
  const wasmImportPath = "starstream-compiler/src/import_wasm.rs";
  const [errors, codegen, component, graph, wasmImports] = await Promise.all(
    [errorsPath, codegenPath, componentPath, graphPath, wasmImportPath].map((file) => Bun.file(join(repo, file)).text()),
  );
  const declared = [...errors.matchAll(/TypeErrorKind::(\w+)(?:\s*\{[^}]*\})?\s*=>\s*error_code!\((E\d+)\)/g)];
  const expected = new Map(declared.map(([, kind, code]) => [`type:${code}`, kind]));
  requireEvidence(expected.size === declared.length
    && enumVariants(errors, "TypeErrorKind").symmetricDifference(new Set(expected.values())).size === 0,
    "The compiler's type error variants and codes differ");
  const recorded = new Map(diagnostics.filter(({ kind }) => kind !== undefined).map(({ id, kind }) => [id, kind]));
  requireEvidence(recorded.size === expected.size && [...expected].every(([id, kind]) => recorded.get(id) === kind),
    "Type error inventory differs from native codes or variants");

  checkTemplates(diagnostics, "codegen", codegen, codegenPath, "\\bself\\.push_error\\(");
  checkTemplates(diagnostics, "component", component, componentPath, "\\bmiette!\\(");
  for (const [source, name, phases] of [
    [graph, "ModuleGraphError", ["module", "parse"]],
    [wasmImports, "ImportWasmError", ["wasm-import"]],
  ] as const) {
    const variants = new Set(diagnostics.filter(({ id, variant }) =>
      variant !== undefined && [...phases].some((phase) => id.startsWith(`${phase}:`))).map(({ variant }) => variant));
    requireEvidence(!enumVariants(source, name).symmetricDifference(variants).size,
      `${name}: declared variants differ from the inventory`);
  }

  const excludedKinds = new Set(diagnostics.flatMap(({ id, exclusion }) => {
    const kind = expected.get(id);
    return exclusion !== undefined && kind !== undefined ? [kind] : [];
  }));
  const parserTests = new Set<string>();
  const parserTemplates = new Set<string>();
  const compilerSrc = "starstream-compiler/src";
  for await (const relative of new Bun.Glob("**/*.rs").scan({ cwd: join(repo, compilerSrc) })) {
    const file = join(compilerSrc, relative);
    const source = await Bun.file(join(repo, file)).text();
    if (!relative.endsWith("/errors.rs") && relative !== "errors.rs") {
      for (const [, kind] of source.matchAll(/TypeErrorKind::(\w+)/g)) {
        requireEvidence(!excludedKinds.has(kind), `Excluded type error ${kind} has a compiler reference`);
      }
    }
    if (!relative.startsWith("parser/")) continue;
    for (const [, template] of source.matchAll(/Rich::custom\(\s*span,\s*(?:format!\(\s*)?"([^"]*)"/g)) {
      parserTemplates.add(template);
    }
    for (const [, name, body] of source.matchAll(/^    fn (\w+)\(\) \{\n([\s\S]*?)^    \}/gm)) {
      if (body.includes(".is_err()")) parserTests.add(`${file}::${name}`);
    }
  }

  const recordedTests = new Set(diagnostics.flatMap(({ upstream, upstream_test }) =>
    upstream_test === undefined ? [] : [`${upstream}::${upstream_test}`]));
  const recordedTemplates = new Set(diagnostics.flatMap(({ parser_template }) =>
    parser_template === undefined ? [] : [parser_template]));
  const missingTests = parserTests.symmetricDifference(recordedTests);
  const missingTemplates = parserTemplates.symmetricDifference(recordedTemplates);
  requireEvidence(!missingTests.size && !missingTemplates.size,
    `Parser inventory differs: tests=${[...missingTests].join(", ")}, templates=${[...missingTemplates].join(", ")}`);
  return expected;
}

function codegenReason(template: string): RegExp {
  const fragments = template.split(/\{[^{}]*\}/g)
    .map((part) => part.replace(/[.*+?^${}()|[\]\\]/g, "\\$&"));
  return new RegExp(`^codegen:(entry|dependency):${fragments.join(".+")}$`);
}

async function audit(progress: boolean): Promise<number> {
  const [{ diagnostic: diagnostics }, diagnosticFlow, executionFlow, archived, executionLock, nativeLock] =
    await Promise.all([
      readToml<{ diagnostic: Diagnostic[] }>(join(workspace, "docs", "compiler-diagnostic-inventory.toml")),
      readToml<{ program: DiagnosticCase[] }>(join(corpus, "FLOW.toml")),
      readToml<{ program: ExecutionCase[] }>(join(executionCorpus, "FLOW.toml")),
      readToml<Lock>(join(workspace, "docs", "legacy-execution.lock")),
      readToml<Lock>(join(executionCorpus, "kink.lock")),
      readToml<Lock>(join(corpus, "kink.lock")),
    ]);
  requireEvidence(new Set(diagnostics.map(({ id }) => id)).size === diagnostics.length, "Duplicate diagnostic IDs");
  const expected = await checkNativeInventory(diagnostics);
  const programs = new Map(diagnosticFlow.program.map((item) => [item.id, item]));
  requireEvidence(programs.size === diagnosticFlow.program.length, "Duplicate KINK case IDs");
  const executionPrograms = new Map(executionFlow.program.map((item) => [item.id, item]));
  const isRejection = (row: Verdict) => row.required && row.verdict === "equal" && row.outcome === "rejected";
  const pastRejections = new Set(archived.compare.verdict
    .filter((row) => isRejection(row) && !("refused" in row)).map(({ program }) => program));
  const currentRejections = new Set(executionLock.compare.verdict
    .filter((row) => row.view === "source-acceptance" && isRejection(row)).map(({ program }) => program));
  const usedCases = new Set<string>();
  const phases = new Map<string, { covered: number; open: number; excluded: number }>();
  let pastTotal = 0;
  let pastCovered = 0;
  let currentTotal = 0;
  let currentCovered = 0;

  for (const item of diagnostics) {
    const phase = item.id.split(":")[0];
    let counts = phases.get(phase);
    if (!counts) {
      counts = { covered: 0, open: 0, excluded: 0 };
      phases.set(phase, counts);
    }
    if (item.exclusion !== undefined) {
      requireEvidence(item.evidence === undefined && item.exclusion.trim(), `${item.id}: invalid exclusion`);
      counts.excluded++;
      continue;
    }
    if (item.evidence === undefined) {
      counts.open++;
      continue;
    }

    const witness = item.evidence;
    const fixture = programs.get(witness.case);
    requireEvidence(fixture, `${item.id}: unknown diagnostic case ${witness.case}`);
    usedCases.add(witness.case);
    const { source, fixture_sources: dependencies = [] } = fixture.inputs;
    for (const input of [source, ...dependencies]) {
      requireEvidence(await Bun.file(join(repo, input.$file)).exists(), `${witness.case}: missing source ${input.$file}`);
    }

    if (item.parse_parity !== undefined) {
      // Archived single-file case IDs contain the path before the folder split.
      const originalId = source.$file.replace("semantics/starstream-krs/syntax/kink/fixtures/invalid/",
        "semantics/starstream-krs/kink/invalid/");
      const expectedId = dependencies.length ? witness.case : originalId;
      requireEvidence(phase === "parse" && item.parse_parity === expectedId,
        `${item.id}: historical parser witness must use the same source`);
      pastTotal++;
      if (pastRejections.has(item.parse_parity)) pastCovered++;
    } else if (phase === "parse") {
      requireEvidence(item.current_parse_parity || item.parity_limit?.trim(),
        `${item.id}: missing grammar parity disposition`);
    }
    if (item.current_parse_parity !== undefined) {
      const current = executionPrograms.get(item.current_parse_parity);
      requireEvidence(phase === "parse" && !dependencies.length && current?.file === source.$file
        && current.expect?.rejected === "parse" && Object.keys(current.expect).length === 1,
        `${item.id}: current parser witness must reject the same source`);
      currentTotal++;
      if (currentRejections.has(item.current_parse_parity)) currentCovered++;
    }

    const snapshot: Snapshot = await Bun.file(join(corpus, "snapshots", "diagnostics", `${witness.case}.json`)).json();
    requireEvidence(snapshot.answer === "rejected" && snapshot.refused?.end === "crate::compiler_diagnostic"
      && snapshot.refused.reason === witness.reason && snapshot.message.trim(),
      `${item.id}: snapshot has the wrong diagnostic or lacks rendered text`);
    if (item.message_contains !== undefined) {
      requireEvidence(snapshot.message.includes(item.message_contains), `${item.id}: snapshot is missing the expected diagnostic detail`);
    }
    if (phase === "codegen") {
      requireEvidence(item.template && codegenReason(item.template).test(witness.reason),
        `${item.id}: witness has a different code generation template`);
    }
    if (phase === "component") {
      requireEvidence(item.template && snapshot.message.includes(item.template.split("{")[0]),
        `${item.id}: snapshot has a different component diagnostic template`);
    }
    if (expected.has(item.id)) {
      const code = item.id.split(":")[1];
      requireEvidence(witness.reason.split("|").some((part) => {
        const [stage, module, actual] = part.split(":");
        return stage === "type" && (module === "entry" || module === "dependency") && actual === code;
      }), `${item.id}: witness does not assert the compiler error code`);
    }
    counts.covered++;
  }

  const unmapped = new Set(programs.keys()).difference(usedCases);
  requireEvidence(!unmapped.size, `KINK cases missing from the inventory: ${[...unmapped].join(", ")}`);
  for (const [phase, { covered, open, excluded }] of [...phases].sort(([a], [b]) => a.localeCompare(b))) {
    console.log(`${phase}: ${covered}/${covered + open} with snapshots, ${excluded} excluded`);
  }
  console.log(`historical KRS parser parity: ${pastCovered}/${pastTotal} with matching rejection`);
  console.log(`current KRS parser parity: ${currentCovered}/${currentTotal} named rejections`);
  const modeled = archived.compare.verdict.filter((row) => row.required && "refused" in row);
  const matching = modeled.filter(({ verdict }) => verdict === "equal").length;
  console.log(`historical normalized compiler parity: ${matching}/${modeled.length} matching rejections`);
  const locked = new Set(nativeLock.compare.verdict
    .filter((row) => row.view === "diagnostics" && isRejection(row)).map(({ program }) => program));
  console.log(`native snapshot lock: ${locked.intersection(usedCases).size}/${usedCases.size} matching rejections`);
  const incomplete = [...phases.values()].some(({ open }) => open > 0)
    || pastCovered !== pastTotal || currentCovered !== currentTotal
    || matching !== modeled.length || locked.symmetricDifference(usedCases).size > 0;
  return !progress && incomplete ? 1 : 0;
}

const { values } = parseArgs({
  options: { progress: { type: "boolean" }, help: { type: "boolean", short: "h" } },
  allowPositionals: false,
});
if (values.help) {
  console.log("Usage: bun typecheck/diagnostics-kink/audit.ts [--progress]");
} else {
  try {
    process.exitCode = await audit(values.progress === true);
  } catch (error) {
    console.error(`audit-diagnostics: ${error instanceof Error ? error.message : error}`);
    process.exitCode = 1;
  }
}
