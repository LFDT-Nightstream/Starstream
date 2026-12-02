import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../typecheck/run";
import { fixtures } from "./fixtures";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
for (const [entry, tests] of Object.entries(fixtures)) {
  const artifact = elaborateGraph(loadModuleGraph(join(import.meta.dir, entry)));
  const stem = entry.slice(0,-".star".length);
  await Bun.write(join(generated, stem+".json"), JSON.stringify(artifact)+"\n");
  for (const [index, name] of tests.entries()) {
    await Bun.write(join(generated, stem+"-"+index+".toml"), `[provenance]
found_by = ${JSON.stringify(entry+"#"+name)}
reason = "Compare actual Starstream and KRS application events in source order."

[inputs]
PGM = { "$data-file" = "${stem}.json" }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ RunTest = { module = ${JSON.stringify(entry)}, index = ${index} } }]
`);
  }
}
