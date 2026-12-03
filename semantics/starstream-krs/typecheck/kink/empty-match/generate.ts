import { join } from "node:path";
import { readToml } from "../../../kink-evidence";

const original = await readToml<{ program: { id: string; text?: string }[] }>(
  join(import.meta.dir, "../../../syntax/kink/nested-expressions/FLOW.toml"),
);
const cases = [
  "empty-match-grouped", "empty-match-field-scrutinee", "empty-match-binary-with-grouped-operand",
  "empty-match-literal", "empty-match-arm", "bare-record-scrutinee-with-second-brace",
].map(id => {
  const source = original.program.find(program => program.id === id)?.text;
  if (source === undefined) throw Error(`Missing original parser-admitted source ${id}`);
  return { id, source };
});
const controls = [
  { id: "grouped-unary", source: "fn test(value: i64) { match (-value) {} }" },
  { id: "empty-record-exhaustiveness", source: "struct Record {} fn test() { match Record {} {} }" },
  { id: "empty-enum-exhaustiveness", source: "enum Empty {} fn test(value: Empty) { match (value) {} }" },
  { id: "nonunit-result", source: "fn test(value: i64) -> i64 { match (value) {} }" },
  { id: "unannotated-initializer", source: "fn test(value: i64) { let local = match (value) {}; }" },
  { id: "sequenced-before-later-error", source: "fn test(value: i64) { match (value) {} let local = missing; }" },
  { id: "integer-range-precedence", source: "fn test() { match (18446744073709551616) {} }" },
  { id: "unsupported-qualified-value", source: "fn test() { match (scope::value) {} }" },
  { id: "unsupported-scoped-block", source: "fn test() { match ({ let local = missing; local }) {} }" },
];
const programs = [...cases, ...controls].map(({ id, source }) => `[[program]]
id = ${JSON.stringify(id)}
text = ${JSON.stringify(source)}
`);
const flow = `# Generated from parser-admitted source witnesses and empty-match checker controls.
[spec]
krs = { package = "starstream-typecheck", definition = "main" }

${programs.join("\n")}
[[projection]]
name = "diagnostic-family"
kind = "accepts"
domain = { exclude = ["unsupported-*"] }

[[projection]]
name = "unmodeled-scrutinee-diagnostics"
kind = "accepts"
domain = ["unsupported-*"]

[[implementation]]
name = "native-starstream-typechecker"
command = ["bun", "native.ts"]
given = "inputs"
views = [
  { projection = "diagnostic-family", required = true },
  { projection = "unmodeled-scrutinee-diagnostics", required = false },
]
`;
const path = join(import.meta.dir, "FLOW.toml");
if (Bun.argv[2] === "--check" && Bun.argv.length === 3) {
  if (await Bun.file(path).text() !== flow) throw Error("Stale empty-match manifest");
} else if (Bun.argv.length === 2) {
  await Bun.write(path, flow);
} else {
  throw Error("Usage: bun generate.ts [--check]");
}
