import assert from "node:assert/strict";
import { join } from "node:path";
import type { WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";

export const fixtureIds = [
  "named",
  "namespace-main",
  "namespace-bridge",
  "transitive-chain",
  "nominal-abi",
  "same-spelling-owners",
  "missing-bare-name",
  "missing-namespace-export",
  "wrong-owner-member",
  "private-member-hidden",
  "direct-runtime",
  "constructor-named",
  "constructor-namespace",
  "constructor-argument-type",
  "constructor-hidden-parameter-type",
  "constructor-hidden-through-bridge",
] as const;
export type FixtureId = typeof fixtureIds[number];
export const runtimeId = "direct-runtime" satisfies FixtureId;
export const testName = "Transitive nominal owner";

export function entry(id: FixtureId) {
  return id + "/main.star";
}

export function fixtureFromEntry(path: string): FixtureId {
  const id = fixtureIds.find(candidate => entry(candidate) === path);
  assert.ok(id, `Unknown transitive nominal fixture ${path}`);
  return id;
}

async function fileBytes(id: FixtureId, name: string) {
  const variant = Bun.file(join(import.meta.dir, "fixtures", id, name));
  const base = id.startsWith("constructor-") ? "constructor-named" : "named";
  const file = await variant.exists() ? variant : Bun.file(join(import.meta.dir, "fixtures", base, name));
  return { $hex: Buffer.from(await file.bytes()).toString("hex") };
}

export async function fixtureInputs(id: FixtureId): Promise<WorkspaceFixture> {
  const names = id.startsWith("constructor-") ? ["provider.star", "shape.star"] : ["bridge.star", "provider.star"];
  if (id === "transitive-chain") names.push("relay.star");
  if (id === "constructor-hidden-through-bridge") names.push("bridge.star");
  return {
    workspace: false,
    entry_path: entry(id),
    source: await fileBytes(id, "main.star"),
    fixture_paths: names.map(name => id + "/" + name),
    fixture_sources: await Promise.all(names.map(name => fileBytes(id, name))),
  };
}
