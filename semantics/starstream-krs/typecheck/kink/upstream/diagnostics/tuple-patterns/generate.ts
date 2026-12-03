import { join } from "node:path";
import { readToml } from "../../../../../kink-evidence";

const selectors = [
  "irrefutable_let_pattern",
  "tuple_expression_and_annotation",
  "nested_tuple_pattern_binds_inner_types",
  "tuple_pattern_arity_mismatch",
  "tuple_pattern_on_non_tuple",
];
const { program } = await readToml<{ program: { id: string; text: string }[] }>(
  join(import.meta.dir, "../../FLOW.toml"),
);
const programs = selectors.map((selector) => {
  const id = `typecheck::tests::${selector}`;
  const upstream = program.find((entry) => entry.id === id);
  if (!upstream) throw new Error(`Missing original source for ${id}`);
  return `[[program]]\nid = ${JSON.stringify(id)}\ntext = ${JSON.stringify(upstream.text)}\n`;
});
const manifest = `# Generated from the pinned native checker sources and one negative control.
[spec]
krs = { package = "starstream-typecheck", definition = "main" }

${programs.join("\n")}
[[program]]
id = "control/unit-pattern-on-boolean-member"
text = """
fn test(pair: (i64, bool)) -> i64 {
    match pair {
        (_, ()) => { 1 },
    }
}
"""

[[projection]]
name = "tuple-pattern-diagnostic-family"
kind = "accepts"

[[implementation]]
name = "native-tuple-checker"
command = ["bun", "native.ts"]
given = "inputs"
views = [{ projection = "tuple-pattern-diagnostic-family", required = true }]
`;
const path = join(import.meta.dir, "FLOW.toml");
if (Bun.argv[2] === "--check" && Bun.argv.length === 3) {
  if (await Bun.file(path).text() !== manifest) throw new Error("Stale tuple-pattern manifest");
} else if (Bun.argv.length === 2) {
  await Bun.write(path, manifest);
} else {
  throw new Error("Usage: bun generate.ts [--check]");
}
