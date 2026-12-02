import { join } from "node:path";
import { readToml } from "../../../../../kink-evidence";

type Programs = { program: { id: string; text: string }[] };

const { program } = await readToml<Programs>(
  join(import.meta.dir, "../../FLOW.toml"),
);
const originals = program.filter(({ id }) => id.startsWith("typecheck::tests::if_is_"));
if (originals.length !== 6) throw new Error("Expected six original ABI narrowing cases");
const controls = await readToml<Programs>(join(import.meta.dir, "controls.toml"));
const cases = [...originals, ...controls.program].map(({ id, text }) =>
  `[[program]]\nid = ${JSON.stringify(id)}\ntext = ${JSON.stringify(text)}\n`);
const linearCase = "typecheck::tests::if_is_linear_violation_error";
const manifest = `# Generated from the pinned native checker sources and controls.toml.
[spec]
krs = { package = "starstream-typecheck", definition = "main" }

${cases.join("\n")}
[[projection]]
name = "abi-narrowing-diagnostic"
kind = "accepts"
domain = { exclude = ["${linearCase}"] }

[[projection]]
name = "linear-abi-narrowing"
kind = "accepts"
domain = ["${linearCase}"]

[[implementation]]
name = "native-abi-narrowing-checker"
command = ["bun", "native.ts"]
given = "inputs"
views = [
  { projection = "abi-narrowing-diagnostic", required = true },
  { projection = "linear-abi-narrowing", required = true },
]
`;

const path = join(import.meta.dir, "FLOW.toml");
if (Bun.argv[2] === "--check" && Bun.argv.length === 3) {
  if (await Bun.file(path).text() !== manifest) throw new Error("Stale ABI narrowing manifest");
} else if (Bun.argv.length === 2) {
  await Bun.write(path, manifest);
} else {
  throw new Error("Usage: bun generate.ts [--check]");
}
