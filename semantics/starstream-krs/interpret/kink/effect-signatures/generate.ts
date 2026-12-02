import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";
import { fixtures } from "./fixture";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });

for (const [entry, { source, stage }] of Object.entries(fixtures)) {
  const graph = elaborateGraph(loadModuleGraph(source));
  const stem = entry.replace(/\.star$/, "");
  const fixture = `${stem}.typed.json`;
  await Promise.all([
    Bun.write(join(generated, fixture), `${JSON.stringify(graph)}\n`),
    Bun.write(join(generated, `${stem}.toml`), `[provenance]
found_by = ${JSON.stringify(stage === "guest" ? "Authored handler control" : `Native diagnostic input ${entry}`)}
reason = "Observe the effect signature at the checked guest boundary."

[inputs]
PGM = { "$data-file" = ${JSON.stringify(fixture)} }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ CallExport = { name = "run", arguments = [] } }]
`),
  ]);
}
