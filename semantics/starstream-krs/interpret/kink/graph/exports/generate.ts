import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadWorkspaceGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../typecheck/run";
import { workspaces } from "./fixtures";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });

for (const [entry, { root, exports, witness }] of Object.entries(workspaces)) {
  const graph = elaborateGraph(loadWorkspaceGraph(root));
  const artifact = `${entry.replaceAll("/", "-")}.typed.json`;
  await Bun.write(join(generated, artifact), JSON.stringify(graph));
  for (const [id, name] of Object.entries(exports)) {
    await Bun.write(join(generated, `${id}.toml`), `[provenance]
found_by = ${JSON.stringify(witness)}
reason = "Invoke exports of the selected checked workspace entry."

[inputs]
PGM = { "$data-file" = ${JSON.stringify(artifact)} }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ CallExport = { name = ${JSON.stringify(name)}, arguments = [] } }]
`);
  }
}
