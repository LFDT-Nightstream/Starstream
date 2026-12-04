import assert from "node:assert/strict";
import { resolve } from "node:path";
import type { WorkspaceFixture } from "../workspace-fixture";

const dependencyPath = "target/wasm32-unknown-unknown/release/sha256lib.wasm";

export async function nativeSnapshotSource(
  source: WorkspaceFixture["source"],
  needsSha256: boolean,
  sha256LibraryDigest = "cd63cad4c4b9ac883656b7a6c24c152c82224c475cb7201ffcef696a71934889",
): Promise<WorkspaceFixture> {
  const fixture: WorkspaceFixture = {
    source, entry_path: "inputs/input.star", fixture_paths: [], fixture_sources: [], workspace: false,
  };
  if (needsSha256) {
    const dependency = Bun.file(Bun.env.STARSTREAM_UPSTREAM_SHA256LIB
      ?? resolve(import.meta.dir, "../../../../..", dependencyPath));
    assert.ok(await dependency.exists(), "Set STARSTREAM_UPSTREAM_SHA256LIB to the pinned SHA-256 library");
    const bytes = await dependency.bytes();
    assert.equal(new Bun.CryptoHasher("sha256").update(bytes).digest("hex"), sha256LibraryDigest);
    fixture.fixture_paths.push(dependencyPath);
    fixture.fixture_sources.push({ $hex: Buffer.from(bytes).toString("hex") });
  }
  return fixture;
}
