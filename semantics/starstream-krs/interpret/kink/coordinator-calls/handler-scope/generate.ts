import assert from "node:assert/strict";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { digest, packageDirectory, sources } from "./fixture";

const [{ loadWorkspaceGraph }, { elaborateGraph }] = await Promise.all([
  import(join(packageDirectory, "syntax/module-graph.ts")),
  import(join(packageDirectory, "typecheck/run.ts")),
]);
const scratch = await mkdtemp(join(tmpdir(), "starstream-coordinator-handler-scope-"));
try {
  for (const [file, bytes] of sources) await Bun.write(join(scratch, file), bytes);
  const artifact = elaborateGraph(loadWorkspaceGraph(scratch));
  const output = join(import.meta.dir, "generated");
  await mkdir(output, { recursive: true });
  await Bun.write(join(output, "checked.json"), JSON.stringify(artifact));
  await Bun.write(join(output, "source-sha256"), digest + "\n");
} finally {
  await rm(scratch, { recursive: true, force: true });
}
