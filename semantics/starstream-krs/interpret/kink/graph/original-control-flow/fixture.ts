import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";

const repository = join(packageDirectory, "../..");
export const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const fixtures = {
  "error.star": { exportName: "assert_small", wasmName: "assert-small", arguments: [[0], [9], [10], [255]] },
  "while_simple.star": { exportName: "main", wasmName: "main", arguments: [[]] },
} as const;
export type Entry = keyof typeof fixtures;
export const sourceFile = (entry: Entry) => `starstream-to-wasm/tests/inputs/${entry}`;
export const snapshotFile = (entry: Entry) => `starstream-to-wasm/tests/snapshots/inputs@${entry}.snap`;
export const sourcePath = (entry: Entry) => join(repository, sourceFile(entry));
export const artifactPath = (entry: Entry) => join(import.meta.dir, "generated", `${entry}.json`);

export function pinned(path: string) {
  const result = Bun.spawnSync(["git", "-C", repository, "show", `${pin}:${path}`]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return result.stdout;
}
