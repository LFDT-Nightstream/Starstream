import { join } from "node:path";
import { readToml } from "../../../../../kink-evidence";

const selectors = [
  "missing_return_after_conditional_return",
  "missing_return_after_loop_return",
  "tail_if_without_else_missing_return_error",
  "if_without_else_value_error",
  "return_on_every_path_in_tail",
  "return_on_every_path",
];
const { program } = await readToml<{ program: { id: string; text: string }[] }>(
  join(import.meta.dir, "../../FLOW.toml"),
);
const inputs = selectors.map((selector) => {
  const id = `typecheck::tests::${selector}`;
  const original = program.find((entry) => entry.id === id);
  if (!original) throw new Error(`Missing original source for ${id}`);
  return { id, text: original.text };
});
inputs.push({
  id: "control/explicit-unit-tail",
  text: "fn compute() -> i64 { () }\n",
});
const programs = inputs.map(({ id, text }) =>
  `[[program]]\nid = ${JSON.stringify(id)}\ntext = ${JSON.stringify(text)}\n`);
const manifest = `# Generated from the pinned native checker inputs and one control.
[spec]
krs = { package = "starstream-typecheck", definition = "main" }

${programs.join("\n")}
[[projection]]
name = "return-path-diagnostic-family"
kind = "accepts"

[[implementation]]
name = "native-starstream-return-checker"
command = ["bun", "native.ts"]
given = "inputs"
views = [{ projection = "return-path-diagnostic-family", required = true }]
`;

const path = join(import.meta.dir, "FLOW.toml");
if (Bun.argv[2] === "--check" && Bun.argv.length === 3) {
  if (await Bun.file(path).text() !== manifest) throw new Error("Stale return-path manifest");
} else if (Bun.argv.length === 2) {
  await Bun.write(path, manifest);
} else {
  throw new Error("Usage: bun generate.ts [--check]");
}
