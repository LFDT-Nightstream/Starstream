import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { checkGraph } from "../../../../typecheck/run";
import { entry, integerInput, nativeTest, pinnedSource, revision, selector, sourceFile, variants } from "./fixture";

pinnedSource();
const generated = join(import.meta.dir, "generated");
const directory = join(generated, "cases");
await mkdir(directory, { recursive: true });
const checked = checkGraph(loadModuleGraph(sourceFile));
if (checked.class !== "finished" || checked.cells.outcome !== "completed") {
  throw new Error(`Pinned u64 matrix did not check (${checked.reason ?? checked.cells.reason ?? checked.class})`);
}
await Bun.write(join(generated, "checked.json"), JSON.stringify(checked.cells.typed_module_graph));
for (const { id, name, arguments: args } of variants) {
  const reason = `Pinned ${revision.slice(0, 12)} u64 assertion ${name}(${args.join(", ")})`;
  await Bun.write(join(directory, `${id}.toml`), `[provenance]
found_by = "${nativeTest}::${selector}"
reason = "${reason}"

[inputs]
PGM = { "$data-file" = "../checked.json" }
ENTRY = "${entry}"
ACTIONS = [{ CallExport = { name = "${name}", arguments = [${args.map(integerInput).join(", ")}] } }]
`);
}
