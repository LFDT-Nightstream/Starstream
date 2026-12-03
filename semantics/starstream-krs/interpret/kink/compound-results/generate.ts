import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { fixtures, packageDirectory, sourcePath } from "./fixture";

const [{ loadModuleGraph }, { elaborateGraph }] = await Promise.all([
  import(join(packageDirectory, "syntax/module-graph.ts")),
  import(join(packageDirectory, "typecheck/run.ts")),
]);
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });

type CheckedGraph = { Modules: { entries: string[]; modules: { Module: {
  id: string;
  program: { Definitions: { definitions: { Script: { name: string; result: unknown } }[] } };
} }[] } };

type CaseValue = string | number | boolean | readonly CaseValue[] | { readonly [name: string]: CaseValue };

function inlineToml(value: CaseValue): string {
  if (Array.isArray(value)) return `[${value.map(inlineToml).join(", ")}]`;
  if (typeof value === "object") {
    const fields = Object.entries(value).map(([name, entry]) => `${name} = ${inlineToml(entry)}`);
    return `{ ${fields.join(", ")} }`;
  }
  return JSON.stringify(value);
}

for (const { entry, name, type, cases } of fixtures) {
  const graph = elaborateGraph(loadModuleGraph(sourcePath(entry))) as CheckedGraph;
  assert.deepEqual(graph.Modules.entries, [entry]);
  assert.equal(graph.Modules.modules.length, 1);
  const { Module } = graph.Modules.modules[0];
  assert.equal(Module.id, entry);
  const definitions = Module.program.Definitions.definitions;
  assert.equal(definitions.length, 1);
  assert.equal(definitions[0].Script.name, name);
  assert.deepEqual(definitions[0].Script.result, type);
  const artifact = entry + ".typed.json";
  await Bun.write(join(generated, artifact), JSON.stringify(graph));

  for (const { id, argument, index, fields } of cases) {
    const returned = { Returned: { ty: type, value: { Variant: { index, fields } }, resources: {} } };
    await Bun.write(join(generated, id + ".toml"), `[provenance]
found_by = "Authored export illustrating the compound script results in semantics-review.md"

[inputs]
PGM = { "$data-file" = ${JSON.stringify(artifact)} }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ CallExport = { name = ${JSON.stringify(name)}, arguments = [${argument}] } }]

[expect]
halt = "stuck"
class = "finished"
compare = ["outcome", "reason", "guest_outcome"]

[expect.cells]
outcome = "completed"
reason = ""
guest_outcome = ${inlineToml(returned)}
`);
  }
}
