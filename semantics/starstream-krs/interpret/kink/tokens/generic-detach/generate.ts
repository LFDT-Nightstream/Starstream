import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../typecheck/run";
import { companion, source } from "./fixture";

const entry = loadModuleGraph(source);
const support = loadModuleGraph(companion);

// The companion supplies the loaded resource declarations. The unmodified
// diagnostic source keeps its own module and the only selected entry.
const artifact = elaborateGraph({ Modules: {
  modules: [...entry.Modules.modules, ...support.Modules.modules],
  entries: entry.Modules.entries,
} });

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
await Bun.write(join(generated, "checked.json"), `${JSON.stringify(artifact)}\n`);
