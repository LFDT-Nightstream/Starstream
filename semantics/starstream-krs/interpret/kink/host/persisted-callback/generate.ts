import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { runDefinition } from "../../../../krs-run";
import { loadModuleGraph } from "../../../../syntax/module-graph";
import { elaborateGraph } from "../../../../typecheck/run";
import { artifactPath, declaration, entry, handle, resource, snapshotPath, sourcePath } from "./fixture";

const graph = elaborateGraph(loadModuleGraph(sourcePath));
const actions = [{ ConstructResource: { target: declaration("Constructor", "Counter::new"), arguments: [] } }];
const end = runDefinition("starstream-interpret", "run", "--input", `PGM=${JSON.stringify(graph)}`,
  "--input", `ENTRY=${JSON.stringify(entry)}`, "--input", `ACTIONS=${JSON.stringify(actions)}`);
assert.equal(end.class, "finished");
assert.equal(end.cells.outcome, "completed");
const [construction] = end.cells.resource_call_results as { Returned: {
  value: { Handle: { id: number; resource: unknown } };
  resources: Record<string, { Live: {
    resource: unknown; point: number; storage: { value: number }; methods: unknown; arguments: unknown[]; locals: unknown;
  } }>;
} }[];
assert.deepEqual(construction.Returned.value.Handle.resource, resource);
const { methods: _methods, ...checkpoint } = construction.Returned.resources[construction.Returned.value.Handle.id].Live;
assert.deepEqual(checkpoint.storage, { value: 7 });
assert.equal(checkpoint.point, 1);

await mkdir(join(import.meta.dir, "generated"), { recursive: true });
const source = await Bun.file(sourcePath).bytes();
await Promise.all([
  Bun.write(artifactPath, JSON.stringify(graph)),
  Bun.write(artifactPath + ".sha256", new Bun.CryptoHasher("sha256").update(source).digest("hex") + "\n"),
  Bun.write(snapshotPath, JSON.stringify([{ Snapshot: { id: handle, ...checkpoint } }])),
]);
