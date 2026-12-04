import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { dirname } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { checkGraph } from "../../../../typecheck/run";
import { artifactPath, fixtures, pinned, sourceFile, sourcePath, type Entry } from "./fixture";

for (const entry of Object.keys(fixtures) as Entry[]) {
  const bytes = pinned(sourceFile(entry));
  assert.deepEqual(Buffer.from(await Bun.file(sourcePath(entry)).bytes()), bytes);
  const checked = checkGraph(loadModuleGraph(sourcePath(entry)));
  assert.equal(checked.class, "finished");
  assert.equal(checked.cells.outcome, "completed", String(checked.cells.reason ?? checked.reason));
  assert.ok(checked.cells.typed_module_graph);
  const artifact = artifactPath(entry);
  await mkdir(dirname(artifact), { recursive: true });
  await Promise.all([
    Bun.write(artifact, JSON.stringify(checked.cells.typed_module_graph) + "\n"),
    Bun.write(artifact + ".sha256", new Bun.CryptoHasher("sha256").update(bytes).digest("hex") + "\n"),
  ]);
}
