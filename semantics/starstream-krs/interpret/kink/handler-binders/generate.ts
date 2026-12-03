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
const control = await Bun.file(sourcePath("parameter-shadow.star")).text();
const renamed = await Bun.file(sourcePath("renamed-parameter-shadow.star")).text();
assert.notEqual(control, renamed);
assert.equal(renamed, control.replace("effect Ask(value:", "effect Ask(input:"));

for (const [entry, fixture] of Object.entries(fixtures)) {
  const graph = elaborateGraph(loadModuleGraph(sourcePath(entry)));
  await Promise.all([
    Bun.write(join(generated, fixture.case + ".typed.json"), JSON.stringify(graph)),
    Bun.write(join(generated, fixture.case + ".toml"), `[provenance]
found_by = "Authored handler binding probe"
reason = "Change only the effect signature's formal name while keeping the clause pattern and outer binding."

[inputs]
PGM = { "$data-file" = ${JSON.stringify(fixture.case + ".typed.json")} }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ RunTest = { module = ${JSON.stringify(entry)}, index = 0 } }]
`),
  ]);
}
