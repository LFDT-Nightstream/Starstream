import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadWorkspaceGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../typecheck/run";
import { cases, directory, entry } from "./fixture";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const checked = elaborateGraph(loadWorkspaceGraph(directory));
await Bun.write(join(generated, "checked-graph.json"), JSON.stringify(checked));

for (const [name, invocation] of Object.entries(cases)) {
  await Bun.write(join(generated, `${name}.actions.json`), JSON.stringify([invocation]));
  await Bun.write(join(generated, `${name}.toml`), `[provenance]
found_by = "starstream-to-wasm/tests/multifile/cross_contract"
reason = "Invoke the original script or anonymous test in the checked workspace."

[inputs]
PGM = { "$data-file" = "checked-graph.json" }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = { "$data-file" = "${name}.actions.json" }
`);
}
