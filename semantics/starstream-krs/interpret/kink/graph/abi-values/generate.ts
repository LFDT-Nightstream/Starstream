import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../typecheck/run";

const entry = "abi-handoff.star";
const artifact = elaborateGraph(loadModuleGraph(join(import.meta.dir, entry)));
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
await Bun.write(join(generated, "abi-handoff.json"), JSON.stringify(artifact) + "\n");
await Bun.write(join(generated, "abi-handoff.toml"), `[provenance]
found_by = "abi-handoff.star#run"
reason = "Compare internal ABI values through narrowing, a helper result, a local, a helper parameter, and a method call."

[inputs]
PGM = { "$data-file" = "abi-handoff.json" }
ENTRY = "abi-handoff.star"
ACTIONS = [{ CallExport = { name = "run", arguments = [] } }]
`);
