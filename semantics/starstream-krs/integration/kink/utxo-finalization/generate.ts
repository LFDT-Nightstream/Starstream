import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fixture, packageDirectory } from "./workspace";

const [{ loadModuleGraph }, { elaborateGraph }] = await Promise.all([
  import(join(packageDirectory, "syntax/module-graph.ts")),
  import(join(packageDirectory, "typecheck/run.ts")),
]);
const scratch = await mkdtemp(join(tmpdir(), "starstream-utxo-scan-source-"));
try {
  const path = join(scratch, fixture.entry);
  await Bun.write(path, fixture.source());
  const artifact = elaborateGraph(loadModuleGraph(path));
  const generated = join(import.meta.dir, "generated");
  await mkdir(generated, { recursive: true });
  await Bun.write(join(generated, "checked.json"), JSON.stringify(artifact));
  await Bun.write(join(generated, "source-sha256"), fixture.digest + "\n");
} finally {
  await rm(scratch, { recursive: true, force: true });
}
