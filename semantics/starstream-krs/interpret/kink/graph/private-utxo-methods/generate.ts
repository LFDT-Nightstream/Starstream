import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../typecheck/run";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const cases = [
  {
    id: "same-instance-storage",
    entry: "private-storage-events.star",
    reason: "Compare application events from private helper calls on two UTXO instances.",
  },
  {
    id: "resume-returns-to-lexical-caller",
    entry: "private-resume-call.star",
    reason: "Compare the event emitted by the public caller after its private helper resumes the constructor.",
  },
];

for (const { id, entry, reason } of cases) {
  const checked = elaborateGraph(loadModuleGraph(join(import.meta.dir, entry)));
  await Bun.write(join(generated, `${id}.json`), JSON.stringify(checked) + "\n");
  await Bun.write(join(generated, `${id}.toml`), `[provenance]
found_by = ${JSON.stringify(`${entry}#invoke`)}
reason = ${JSON.stringify(reason)}

[inputs]
PGM = { "$data-file" = ${JSON.stringify(`${id}.json`)} }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [{ CallExport = { name = "invoke", arguments = [] } }]
`);
}
