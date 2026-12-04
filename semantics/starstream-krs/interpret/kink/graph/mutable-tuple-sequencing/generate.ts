import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { dirname } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { checkGraph } from "../../../../typecheck/run";
import { artifactPath, sourcePath } from "./fixture";

const checked = checkGraph(loadModuleGraph(sourcePath));
assert.equal(checked.class, "finished");
assert.equal(checked.cells.outcome, "completed", String(checked.cells.reason ?? checked.reason));
assert.ok(checked.cells.typed_module_graph);
const source = await Bun.file(sourcePath).bytes();
await mkdir(dirname(artifactPath), { recursive: true });
await Promise.all([
  Bun.write(artifactPath, JSON.stringify(checked.cells.typed_module_graph) + "\n"),
  Bun.write(artifactPath + ".sha256", new Bun.CryptoHasher("sha256").update(source).digest("hex") + "\n"),
]);
