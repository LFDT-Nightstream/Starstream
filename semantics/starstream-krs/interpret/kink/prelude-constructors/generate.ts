import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";
import { assertCheckedConstructors, cases, entry, sourceFile } from "./fixture";

const checked = elaborateGraph(loadModuleGraph(sourceFile));
assertCheckedConstructors(checked);
const generated = join(import.meta.dir, "generated");
const caseDirectory = join(generated, "cases");
await mkdir(caseDirectory, { recursive: true });
await Bun.write(join(generated, "checked.json"), JSON.stringify(checked));
for (const { name, expected } of cases) {
  const id = name.replaceAll("_", "-");
  await Bun.write(join(caseDirectory, `${id}.toml`), `[provenance]
found_by = "interpret/kink/prelude-constructors/prelude.star::${name}"
reason = "Authored runtime wrapper exercising a grounded prelude constructor and a tail match."

[inputs]
PGM = { "$data-file" = "../checked.json" }
ENTRY = "${entry}"
ACTIONS = [{ CallExport = { name = "${name}", arguments = [] } }]

[expect]
halt = "stuck"
class = "finished"
compare = ["outcome", "guest_outcome"]

[expect.cells]
outcome = "completed"
guest_outcome = { Returned = { ty = "I64", value = ${expected}, resources = {} } }
`);
}
