import { mkdir } from "node:fs/promises";
import { join, basename } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../typecheck/run";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const sources = [
  join(import.meta.dir, "../nested-variant-patterns/execute_nested_original.star"),
  join(import.meta.dir, "yield-sites.star"),
];
for (const source of sources) {
  const entry = basename(source);
  const stem = entry.slice(0, -".star".length);
  const artifact = elaborateGraph(loadModuleGraph(source));
  await Bun.write(join(generated, stem + ".json"), JSON.stringify(artifact) + "\n");
  await Bun.write(join(generated, stem + ".toml"), `[provenance]
found_by = ${JSON.stringify(entry)}
reason = "Reach nested row selection, or distinguish a wildcard's yield from the next source yield."

[inputs]
PGM = { "$data-file" = "${stem}.json" }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ RunTest = { module = ${JSON.stringify(entry)}, index = 0 } }]
`);
}
