import { strictEqual } from "node:assert/strict";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";
import type { Attestation, Companion } from "./rebind-score";

export async function checkCompanion(source: Uint8Array, attestation: Attestation, role: "consumer" | "provider"): Promise<Companion> {
  const source_sha256 = new Bun.CryptoHasher("sha256").update(source).digest("hex");
  strictEqual(source_sha256, attestation.source_digest);
  const artifact_sha256 = role === "consumer" ? attestation.consumer_digest : attestation.provider_digest;
  const entry_path = role + "-" + artifact_sha256 + ".star";
  const graph = await loadFixtureGraph({
    source: { $hex: source.toHex() }, entry_path, workspace: false, fixture_paths: [], fixture_sources: [],
  });
  return { source_sha256, artifact_sha256, entry_path, checked: elaborateGraph(graph) as Companion["checked"] };
}
