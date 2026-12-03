import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";

const fixture = "interpret/kink/fixtures/execution/resume-with-storage.star";
const graph = loadModuleGraph(join(packageDirectory, fixture));
const checked = elaborateGraph(graph);
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
await Promise.all([
  Bun.write(join(generated, "checked.json"), JSON.stringify(checked)),
  Bun.write(join(generated, "resume-with-storage.toml"), `[provenance]
found_by = ${JSON.stringify(fixture)}
reason = "Run a suspended UTXO's saved continuation through a checked method call"

[inputs]
PGM = { "$data-file" = "checked.json" }
ENTRY = ${JSON.stringify(graph.Modules.entries[0])}
ACTIONS = [{ CallExport = { name = "example", arguments = [] } }]
`),
]);
