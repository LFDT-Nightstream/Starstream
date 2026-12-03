import { mkdir } from "node:fs/promises";
import { basename, join } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";
import { cases } from "./fixtures";

const requested = Bun.argv.slice(2);
for (const id of requested) {
  if (!cases.some((fixture) => fixture.id === id)) throw new Error(`Unknown effect case ${id}`);
}
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const checked = new Map<string, unknown>();

for (const fixture of cases) {
  const { id, file, test, witness } = fixture;
  if (requested.length && !requested.includes(id)) continue;
  if (!checked.has(file)) checked.set(file, elaborateGraph(loadModuleGraph(join(packageDirectory, file))));
  const entry = basename(file);
  const action = test === undefined
    ? `CallExport = { name = ${JSON.stringify(fixture.name)}, arguments = [] }`
    : `RunTest = { module = ${JSON.stringify(entry)}, index = ${test.index} }`;
  const typed = `${id}.typed.json`;
  await Promise.all([
    Bun.write(join(generated, typed), JSON.stringify(checked.get(file))),
    Bun.write(join(generated, `${id}.toml`), `[provenance]
found_by = ${JSON.stringify(witness)}
reason = ${JSON.stringify(`Compare termination and ordered scalar event payloads for ${file}`)}

[inputs]
PGM = { "$data-file" = ${JSON.stringify(typed)} }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ ${action} }]
`),
  ]);
}
