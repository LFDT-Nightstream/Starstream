import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";
import { cases, entry, source } from "./fixtures";

const generated = join(import.meta.dir, "generated");
const checked = elaborateGraph(loadModuleGraph(source));
await mkdir(generated, { recursive: true });
await Bun.write(join(generated, "checked.json"), JSON.stringify(checked) + "\n");
for (const [index, fixture] of cases.entries()) {
  await Bun.write(join(generated, `${fixture.id}.toml`), `[provenance]
found_by = ${JSON.stringify(`${entry}#${fixture.label}`)}
reason = "Compare the same source-backed concrete UTXO result across the guest and native component."

[inputs]
PGM = { "$data-file" = "checked.json" }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ RunTest = { module = ${JSON.stringify(entry)}, index = ${index} } }]
`);
}
