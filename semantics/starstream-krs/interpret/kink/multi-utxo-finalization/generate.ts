import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { digest, entry, packageDirectory, source } from "./fixture";

const [{ loadModuleGraph }, { elaborateGraph }] = await Promise.all([
  import(join(packageDirectory, "syntax/module-graph.ts")),
  import(join(packageDirectory, "typecheck/run.ts")),
]);
const scratch = await mkdtemp(join(tmpdir(), "starstream-multi-utxo-source-"));
try {
  const path = join(scratch, entry);
  await Bun.write(path, source());
  const artifact = elaborateGraph(loadModuleGraph(path));
  const output = join(import.meta.dir, "generated");
  await mkdir(output, { recursive: true });
  await Bun.write(join(output, "checked.json"), JSON.stringify(artifact));
  await Bun.write(join(output, "source-sha256"), digest + "\n");
} finally {
  await rm(scratch, { recursive: true, force: true });
}
