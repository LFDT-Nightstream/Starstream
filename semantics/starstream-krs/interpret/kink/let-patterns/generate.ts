import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { checkGraph } from "../../../typecheck/run";
import { nativeTest, pinnedFixtures } from "./fixture";

const generated = join(import.meta.dir, "generated");
const directory = join(generated, "cases");
await mkdir(directory, { recursive: true });
for (const { entry, selector, source, cases } of await pinnedFixtures()) {
  const file = join(generated, entry);
  const checkedFile = `${selector}.checked.json`;
  await Bun.write(file, source);
  const checked = checkGraph(loadModuleGraph(file));
  if (checked.class !== "finished" || checked.cells.outcome !== "completed") {
    throw new Error(`Pattern source ${entry} did not check (${checked.reason ?? checked.cells.reason ?? checked.class})`);
  }
  await Bun.write(join(generated, checkedFile), JSON.stringify(checked.cells.typed_module_graph));
  for (const { id, name, returned } of cases) {
    await Bun.write(join(directory, `${id}.toml`), `[provenance]
found_by = "${nativeTest}::${selector}"

[inputs]
PGM = { "$data-file" = "../${checkedFile}" }
ENTRY = "${entry}"
ACTIONS = [{ CallExport = { name = "${name}", arguments = [] } }]

[expect]
halt = "stuck"
class = "finished"
compare = ["outcome", "guest_outcome"]

[expect.cells]
outcome = "completed"
guest_outcome = { Returned = { ty = "I64", value = ${returned}, resources = {} } }
`);
  }
}
