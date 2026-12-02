// Import native parser snapshot inputs as KINK cases and preserve their AST evidence.
import { join, resolve } from "node:path";

type Snapshot = {
  test: string;
  module: string;
  source: string;
  snapshot: string;
  snippet: string;
  wrapper: "declaration" | "expression" | "statement";
};

// The native AST observer can already express these terms in the KRS vocabulary.
const astProjections = new Set([
  "parser::expression::primary::disclose::tests::disclose_binary_expression",
  "parser::expression::primary::disclose::tests::disclose_identifier",
  "parser::expression::primary::emit_raise_runtime::tests::runtime_call",
  "parser::expression::primary::if_expr::tests::if_else_if",
  "parser::expression::primary::literal::tests::boolean_literal",
  "parser::expression::primary::literal::tests::identifier",
  "parser::expression::primary::literal::tests::integer_literal",
  "parser::expression::primary::literal::tests::integer_literal_binary",
  "parser::expression::primary::literal::tests::integer_literal_hex",
  "parser::expression::primary::literal::tests::integer_literal_octal",
  "parser::expression::primary::literal::tests::unit_literal",
  "parser::expression::primary::tests::grouping",
  "parser::expression::primary::tests::nested_tuple_expression",
  "parser::expression::primary::tests::tuple_expression",
  "parser::expression::tests::arithmetic_precedence",
  "parser::expression::tests::function_call_no_args",
  "parser::statement::tests::assignment",
  "parser::statement::tests::assignment_to_identifier_starting_with_let",
  "parser::statement::tests::expression_statement",
  "parser::statement::tests::identifier_starting_with_return",
  "parser::statement::tests::identifier_starting_with_true",
  "parser::statement::tests::return_with_value",
  "parser::statement::tests::return_without_value",
]);
const manualAst = [
  "import_named", "import_named_multiple", "import_named_with_alias", "import_path_named",
  "import_path_named_alias", "import_path_namespace", "import_path_parent_relative",
].map((name) => `parser::definition::import::tests::${name}`);

const directory = import.meta.dir;
const workspace = resolve(directory, "../../..");
const repo = resolve(workspace, "../..");
const parser = "starstream-compiler/src/parser";
const inventory = join(workspace, "docs", "kink-upstream-migration.toml");
const current = await Bun.file(inventory).text();
const { baseline } = Bun.TOML.parse(current) as { baseline: string };

function git(...args: string[]): string {
  const result = Bun.spawnSync(["git", ...args], { cwd: repo, stderr: "pipe" });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString().trim());
  return result.stdout.toString();
}

const snapshots: Snapshot[] = [];
for (const file of git("ls-tree", "-r", "--name-only", baseline, "--", parser).trimEnd().split("\n")) {
  if (!file.endsWith(".snap")) continue;
  const test = /__tests__(.+)\.snap$/.exec(file)?.[1];
  if (!test) continue;
  const header = git("show", `${baseline}:${file}`).split("\n---\n", 1)[0];
  const description = /^description: (".*")$/m.exec(header)?.[1];
  const source = /^source: (.+)$/m.exec(header)?.[1];
  if (!description || !source) continue;
  const module = source.slice("starstream-compiler/src/".length)
    .replace(/\/mod\.rs$|\.rs$/g, "").replaceAll("/", "::") + "::tests";
  if (module === "parser::definition::import::tests") continue;
  const text: string = JSON.parse(description);
  const prefix = "Code:\n\n";
  if (!text.startsWith(prefix)) continue;
  const wrapper = module.startsWith("parser::definition::") ? "declaration"
    : module.startsWith("parser::expression::") ? "expression"
      : module === "parser::statement::tests" ? "statement" : undefined;
  if (wrapper === undefined) continue;
  snapshots.push({ test, module, source, snapshot: file, snippet: text.slice(prefix.length), wrapper });
}
snapshots.sort((a, b) => selector(a).localeCompare(selector(b)));

function selector(snapshot: Snapshot): string {
  return `${snapshot.module}::${snapshot.test}`;
}

function fixture({ snippet, wrapper }: Snapshot): string {
  return wrapper === "declaration" ? snippet : `script fn upstream_fixture() {\n${snippet}\n}\n`;
}

const begin = "# BEGIN GENERATED PARSER SNAPSHOTS";
const end = "# END GENERATED PARSER SNAPSHOTS";
const manifestPath = join(directory, "FLOW.toml");
const existing = await Bun.file(manifestPath).text();
const generated = snapshots.map((snapshot) => `[[program]]
id = ${JSON.stringify(selector(snapshot))}
text = ${JSON.stringify(fixture(snapshot))}
`).join("\n");
const manifest = existing.includes(begin)
  ? existing.slice(0, existing.indexOf(begin)) + begin + "\n" + generated + existing.slice(existing.indexOf(end))
  : existing.replace("[[projection]]", `${begin}\n${generated}${end}\n\n[[projection]]`);
const observed = [...manualAst, ...snapshots.filter((snapshot) => astProjections.has(selector(snapshot))).map(selector)];
const domain = `domain = { include = [\n${observed.map((id) => `  ${JSON.stringify(id)},`).join("\n")}\n] }`;
await Bun.write(manifestPath, manifest.replace(/domain = \{ (?:exclude|include) = \[[\s\S]*?\] \}/, domain));

const markers = ["# BEGIN GENERATED PARSER MAPPINGS", "# END GENERATED PARSER MAPPINGS"];
const groups = Map.groupBy(snapshots, ({ module }) => module);
const rows = [...groups].map(([module, cases]) => {
  const lines = cases.map((snapshot) => {
    const mapped = astProjections.has(selector(snapshot));
    const observations = mapped ? ["acceptance", "ast"] : ["acceptance"];
    const gap = mapped ? "" : ', pending = "The full native AST snapshot is retained. A KRS AST projection for this shape remains open."';
    return `  { test = ${JSON.stringify(snapshot.test)}, snapshot = ${JSON.stringify(snapshot.snapshot)}, wrapper = ${JSON.stringify(snapshot.wrapper)}, observations = ${JSON.stringify(observations)}${gap} },`;
  });
  return `[[mapping]]
native_source = ${JSON.stringify(cases[0].source)}
native_module = ${JSON.stringify(module)}
corpus = "syntax/kink/upstream"
run_status = "unrun"
cases = [
${lines.join("\n")}
]
`;
}).join("\n");
const replacement = `${markers[0]}\n${rows}${markers[1]}`;
await Bun.write(inventory, current.includes(markers[0])
  ? current.slice(0, current.indexOf(markers[0])) + replacement + current.slice(current.indexOf(markers[1]) + markers[1].length)
  : current.trimEnd() + "\n\n" + replacement + "\n");
console.log(`Authored ${snapshots.length} KINK fixtures from pinned parser snapshots.`);
