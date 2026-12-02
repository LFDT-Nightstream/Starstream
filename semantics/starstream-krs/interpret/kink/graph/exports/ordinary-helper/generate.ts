import { mkdir } from "node:fs/promises";
import { dirname, join } from "node:path";
import { loadModuleGraph } from "../../../../../syntax/module-graph";
import { checkGraph } from "../../../../../typecheck/run";
import { actions, entry, nativeTest, pinnedFixture } from "./fixture";

const generated = join(import.meta.dir, "generated");
const sources = join(generated, "source");
const cases = join(generated, "cases");
await mkdir(cases, { recursive: true });
for (const [path, bytes] of pinnedFixture()) {
  const target = join(sources, path);
  await mkdir(dirname(target), { recursive: true });
  await Bun.write(target, bytes);
}
const result = checkGraph(loadModuleGraph(join(sources, entry)));
if (result.class !== "finished" || result.cells.outcome !== "completed") {
  throw new Error(`Pinned helper fixture failed to check (${result.reason ?? result.cells.reason ?? result.class})`);
}
await Bun.write(join(generated, "checked.json"), JSON.stringify(result.cells.typed_module_graph));
for (const { id, name, arguments: values } of actions) {
  await Bun.write(join(cases, `${id}.toml`), `[provenance]
found_by = ${JSON.stringify(nativeTest)}
reason = "Check lookup through the selected entry's coordination-script export boundary"

[inputs]
PGM = { "$data-file" = "../checked.json" }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ CallExport = { name = ${JSON.stringify(name)}, arguments = ${JSON.stringify(values)} } }]
`);
}
