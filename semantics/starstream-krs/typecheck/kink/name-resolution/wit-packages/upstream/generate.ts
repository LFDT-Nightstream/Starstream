import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { readToml } from "../../../../../kink-evidence";

const selectors = [
  "duplicate_namespace_import_error",
  "enum_cannot_collide_with_namespace_import_error",
  "namespace_import_cannot_shadow_prelude_error",
  "namespace_import_runtime_call",
  "namespace_import_without_runtime_error",
  "namespace_unknown_function_error",
  "runtime_without_keyword_error",
  "unknown_import_function_error",
  "unknown_import_interface_error",
  "unknown_import_package_error",
  "user_type_cannot_shadow_prelude",
];
const { program } = await readToml<{ program: { id: string; text: string }[] }>(
  join(import.meta.dir, "../../../upstream/FLOW.toml"),
);
const cases = selectors.map((selector) => {
  const id = `typecheck::tests::${selector}`;
  const original = program.find((entry) => entry.id === id);
  if (!original) throw new Error(`Missing original ${id}`);
  return { id, path: selector + ".star", source: original.text };
});
const programs = cases.map(({ id, path }) => `[[program]]
id = ${JSON.stringify(id)}
text = "compile"
inputs = { source = { "$file" = "cases/${path}" }, entry_path = "${path}" }
`);
const manifest = `# Generated from the pinned native checker inputs.
[spec]
krs = { package = "starstream-diagnostic-input", definition = "main" }

${programs.join("\n")}
[[projection]]
name = "wit-namespace-check"
kind = "end"
compare = ["diagnostic"]

[[implementation]]
name = "native-upstream-wit-checker"
command = ["bun", "observe.ts", "--native"]
given = "inputs"
time_ms = 120000
omits = ["k", "operation", "source", "entry_path", "fixture_paths", "fixture_sources", "workspace", "needs_sha256lib", "test_name", "test_suite", "fixture_arguments"]
views = [{ projection = "wit-namespace-check", required = false }]

[[implementation]]
name = "krs-upstream-wit-checker"
command = ["bun", "observe.ts"]
given = "inputs"
time_ms = 120000
omits = ["k", "operation", "source", "entry_path", "fixture_paths", "fixture_sources", "workspace", "needs_sha256lib", "test_name", "test_suite", "fixture_arguments"]
views = [{ projection = "wit-namespace-check", required = false }]

[[check]]
name = "upstream-wit-namespace"
projection = "wit-namespace-check"
subjects = ["native-upstream-wit-checker", "krs-upstream-wit-checker"]
`;
const documents = new Map([["FLOW.toml", manifest], ...cases.map(({ path, source }) => [`cases/${path}`, source] as const)]);
if (Bun.argv[2] === "--check" && Bun.argv.length === 3) {
  for (const [path, content] of documents) {
    if (await Bun.file(join(import.meta.dir, path)).text() !== content) throw new Error(`Stale fixture ${path}`);
  }
} else if (Bun.argv.length === 2) {
  await mkdir(join(import.meta.dir, "cases"), { recursive: true });
  await Promise.all([...documents].map(([path, content]) => Bun.write(join(import.meta.dir, path), content)));
} else {
  throw new Error("Usage: bun generate.ts [--check]");
}
