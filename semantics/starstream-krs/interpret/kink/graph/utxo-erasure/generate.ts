import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../typecheck/run";
import { originalEntry, originalSource, wrappedSource, wrapperEntry, wrapperLabel } from "./fixtures";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const groups = [
  {
    entry: originalEntry,
    source: await originalSource(),
    reason: "Observe the exact original checked program returning an erased UTXO handle.",
    invocations: [
      { id: "early-return", selector: "early", action: '{ CallExport = { name = "early", arguments = [true] } }' },
      { id: "tail-return", selector: "early", action: '{ CallExport = { name = "early", arguments = [false] } }' },
      { id: "reassigned-return", selector: "upcasts", action: '{ CallExport = { name = "upcasts", arguments = [] } }' },
    ],
  },
  {
    entry: wrapperEntry,
    source: await wrappedSource(),
    reason: "Compare the lifecycle of the UTXO outputs through the appended unit-returning native test.",
    invocations: [{
      id: "wrapper-lifecycle", selector: wrapperLabel,
      action: `{ RunTest = { module = ${JSON.stringify(wrapperEntry)}, index = 0 } }`,
    }],
  },
];

for (const { entry, source, reason, invocations } of groups) {
  const path = join(generated, entry);
  await Bun.write(path, source);
  const checked = elaborateGraph(loadModuleGraph(path));
  const artifact = entry + ".json";
  await Bun.write(join(generated, artifact), JSON.stringify(checked) + "\n");
  for (const { id, selector, action } of invocations) {
    await Bun.write(join(generated, id + ".toml"), `[provenance]
found_by = ${JSON.stringify(entry + "#" + selector)}
reason = ${JSON.stringify(reason)}

[inputs]
PGM = { "$data-file" = ${JSON.stringify(artifact)} }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = [${action}]
`);
  }
}
