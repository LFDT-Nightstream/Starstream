import assert from "node:assert/strict";
import { join, resolve } from "node:path";
import type { WorkspaceFixture } from "../../../../../syntax/kink/workspace-fixture";

export const workspace = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../../.."));
export const selectors = ["qualified-emit", "qualified-raise", "qualified-handler"] as const;
export type Selector = typeof selectors[number];

export async function fixtureInputs(selector: Selector): Promise<WorkspaceFixture> {
  const provider = await Bun.file(join(import.meta.dir,
    "../../../../diagnostics-kink/upstream/fixtures/module_exports_all_local_definition_kinds/1/defs.star")).bytes();
  assert.equal(new Bun.CryptoHasher("sha256").update(provider).digest("hex"),
    "46929bc672edbecab6f31dab8df52a857230e0bb5ae0d699011367b4c346c826");
  const source = await Bun.file(join(import.meta.dir, "../fixtures", selector + ".star")).bytes();
  return {
    entry_path: "main.star",
    workspace: true,
    source: { $hex: source.toHex() },
    fixture_paths: ["defs.star"],
    fixture_sources: [{ $hex: provider.toHex() }],
  };
}
