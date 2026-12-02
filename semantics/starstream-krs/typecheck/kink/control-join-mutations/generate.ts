import { join } from "node:path";
import { readToml } from "../../../kink-evidence";
import { pinnedFixture, selector as returnPathSelector } from "../../../interpret/kink/return-paths/fixture";

const original = await readToml<{ program: { id: string; text: string }[] }>(
  join(import.meta.dir, "../upstream/FLOW.toml"),
);
const selectors = [
  "if_branch_mismatch_with_integer_literal_error",
  "if_else_record_field_order_mismatch_error",
  "if_else_structural_records_unify",
  "match_arms_record_field_order_mismatch_error",
  "match_arms_record_shape_mismatch_error",
  "match_arms_structural_records_unify",
  "match_int_literal_takes_scrutinee_type",
];
const programs = selectors.map((selector) => {
  const id = `typecheck::tests::${selector}`;
  const program = original.program.find((candidate) => candidate.id === id);
  if (!program) throw new Error(`Missing original source for ${id}`);
  return `[[program]]
id = ${JSON.stringify(id)}
text = ${JSON.stringify(program.text)}
`;
});
const { source: returnPaths } = await pinnedFixture();
programs.push(`[[program]]
id = ${JSON.stringify(returnPathSelector)}
text = ${JSON.stringify(returnPaths)}
`);
const scalarBinding = join(import.meta.dir, "../../../interpret/kink/fixtures/execution/scalar-pattern-binding.star");
programs.push(`[[program]]
id = "scalar-pattern-binding"
text = ${JSON.stringify(await Bun.file(scalarBinding).text())}
`);
const manifest = `# Generated from pinned upstream test inputs and the scalar pattern control.
[spec]
krs = { package = "starstream-typecheck", definition = "main" }

${programs.join("\n")}
[[patterns]]
files = "PATTERNS.toml"
`;
const path = join(import.meta.dir, "FLOW.toml");
if (Bun.argv[2] === "--check") {
  if (await Bun.file(path).text() !== manifest) throw new Error("Stale control-join mutation manifest");
} else if (Bun.argv.length === 2) {
  await Bun.write(path, manifest);
} else {
  throw new Error("Usage: bun generate.ts [--check]");
}
