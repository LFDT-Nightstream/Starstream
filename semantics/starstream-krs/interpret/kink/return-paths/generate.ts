import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { checkGraph } from "../../../typecheck/run";
import { entry, nativeTest, pinnedFixture, selector } from "./fixture";

const { source, cases } = await pinnedFixture();
const generated = join(import.meta.dir, "generated");
const directory = join(generated, "cases");
await mkdir(directory, { recursive: true });
const sourceFile = join(generated, entry);
await Bun.write(sourceFile, source);
const checked = checkGraph(loadModuleGraph(sourceFile));
if (checked.class !== "finished" || checked.cells.outcome !== "completed") {
  throw new Error(`Return paths did not check (${checked.reason ?? checked.cells.reason ?? checked.class})`);
}
await Bun.write(join(generated, "checked.json"), JSON.stringify(checked.cells.typed_module_graph));
for (const { id, name, argument, returned } of cases) {
  await Bun.write(join(directory, `${id}.toml`), `[provenance]
found_by = "${nativeTest}::${selector}"

[inputs]
PGM = { "$data-file" = "../checked.json" }
ENTRY = "${entry}"
ACTIONS = [{ CallExport = { name = "${name}", arguments = [${argument}] } }]

[expect]
halt = "stuck"
class = "finished"
compare = ["outcome", "guest_outcome"]

[expect.cells]
outcome = "completed"
guest_outcome = { Returned = { ty = "I64", value = ${returned}, resources = {} } }
`);
}
