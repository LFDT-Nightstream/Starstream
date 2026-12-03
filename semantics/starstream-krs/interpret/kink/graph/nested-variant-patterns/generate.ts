import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../typecheck/run";
import { fixtures } from "./fixtures";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
for (const [entry, fixture] of Object.entries(fixtures)) {
  const artifact = elaborateGraph(loadModuleGraph(join(import.meta.dir,entry)));
  const stem = entry.slice(0, -".star".length);
  await Bun.write(join(generated, stem + ".json"), JSON.stringify(artifact) + "\n");
  const action = "CallExport" in fixture.action
    ? '{ CallExport = { name = "get_bar", arguments = [] } }'
    : '{ RunTest = { module = ' + JSON.stringify(entry) + ', index = 0 } }';
  await Bun.write(join(generated, stem + ".toml"), `[provenance]
found_by = ${JSON.stringify("origin" in fixture ? fixture.origin : entry)}
reason = "Compare native and guest execution for the exact module or its appended embedded test."

[inputs]
PGM = { "$data-file" = "${stem}.json" }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [${action}]
`);
}
