import assert from "node:assert/strict";
import { join } from "node:path";
import type { WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";

export type Diagnostic = { module: string; code: string; kind: string };
type Case = { name: string; sourceSha256: string; diagnostics: Diagnostic[]; events?: number[] };

export async function fixture() {
  const scope = Bun.argv[3];
  assert.ok(scope === undefined || scope === "nested-option" || scope === "fixed-tuple-constructors"
    || scope === "ordinary-tuple-constructors");
  const directory = scope === "ordinary-tuple-constructors"
    ? join(import.meta.dir, "../tuple-let-else-modes/constructors")
    : scope === undefined ? import.meta.dir : join(import.meta.dir, scope);
  const receipt = await Bun.file(join(directory, "NATIVE-RECEIPT.json")).json() as {
    starstream: string;
    checkerSha256: string;
    guestSha256: string;
    cases: Case[];
  };
  assert.equal(receipt.starstream, "583a8b2511f3ada84e9d10e2977b357e8bbc468a");

  const { protocol, inputs } = await Bun.stdin.json() as {
    protocol: string;
    inputs: Pick<WorkspaceFixture, "entry_path" | "source"> & { test_name?: string };
  };
  assert.equal(protocol, "kink-implementation/6");
  const expected = receipt.cases.find(({ name }) => inputs.entry_path === name + ".star");
  assert.ok(expected, "Register the exact source in the pinned native receipt");
  const bytes = Buffer.from(inputs.source.$hex, "hex");
  assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), expected.sourceSha256);
  assert.deepEqual(bytes, Buffer.from(await Bun.file(join(directory, "fixtures", inputs.entry_path)).bytes()));
  const workspace: WorkspaceFixture = { ...inputs, workspace: false, fixture_paths: [], fixture_sources: [] };
  return { inputs, workspace, expected, receipt };
}
