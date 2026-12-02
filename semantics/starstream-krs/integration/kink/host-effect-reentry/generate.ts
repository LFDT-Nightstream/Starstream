import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fixtures, source, workspace } from "./fixture";

const [{ loadModuleGraph }, { elaborateGraph }] = await Promise.all([
  import(join(workspace, "syntax/module-graph.ts")),
  import(join(workspace, "typecheck/run.ts")),
]);
const scratch = await mkdtemp(join(tmpdir(), "starstream-effect-reentry-source-"));
try {
  const generated = join(import.meta.dir, "generated");
  await mkdir(generated, { recursive: true });
  for (const fixture of fixtures) {
    const path = join(scratch, fixture.entry);
    await Bun.write(path, source(fixture));
    const artifact = elaborateGraph(loadModuleGraph(path));
    await Bun.write(join(generated, fixture.artifact), JSON.stringify(artifact));
    await Bun.write(join(generated, `${fixture.artifact}.sha256`), fixture.digest + "\n");
  }
} finally {
  await rm(scratch, { recursive: true, force: true });
}
