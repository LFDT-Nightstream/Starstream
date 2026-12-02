import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph, loadWorkspaceGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";
import { assertTestSelector, cases, modules, repository } from "./fixtures";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });

for (const [entry, { directory, companions }] of Object.entries(modules)) {
  const root = join(repository, directory);
  const graph = companions.length ? loadWorkspaceGraph(root) : loadModuleGraph(join(root, entry));
  const checked = elaborateGraph(graph);
  for (const fixture of cases.filter((fixture) => fixture.entry === entry)) assertTestSelector(checked, fixture);
  await Bun.write(join(generated, `${entry}.checked.json`), JSON.stringify(checked));
}

for (const { id, entry, index, label } of cases) {
  const baseline = modules[entry].companions.length ? "multifile/public_utxo" : `inputs/${entry}`;
  await Bun.write(join(generated, `${id}.toml`), `[provenance]
found_by = ${JSON.stringify(`${baseline}/test-${index + 1}`)}
reason = ${JSON.stringify(`Execute ${modules[entry].directory}/${entry}#${label} by its checked module and declaration ordinal.`)}

[inputs]
PGM = { "$data-file" = ${JSON.stringify(`${entry}.checked.json`)} }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ RunTest = { module = ${JSON.stringify(entry)}, index = ${index} } }]
`);
}
