import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { artifactPath, digest, entries, sourcePath, sources, workspace } from "./fixture";

const [{ loadModuleGraph }, { elaborateGraph }] = await Promise.all([
  import(join(workspace, "syntax/module-graph.ts")),
  import(join(workspace, "typecheck/run.ts")),
]);
const sourceBytes = await sources();
await mkdir(join(import.meta.dir, "generated"), { recursive: true });
for (const [index, entry] of entries.entries()) {
  const path = artifactPath(entry);
  const checked = elaborateGraph(loadModuleGraph(sourcePath(entry)));
  await Bun.write(path, JSON.stringify(checked));
  await Bun.write(path + ".sha256", digest(sourceBytes[index]) + "\n");
}
