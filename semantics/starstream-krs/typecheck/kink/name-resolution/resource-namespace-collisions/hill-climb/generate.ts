import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadFixtureGraph } from "../../../../../syntax/kink/workspace-fixture";
import { encodeGraphInput } from "../../../../run";

type Fixture = {
  id: string;
  files: { path: string; fixture: string; sha256: string }[];
};

const cases = [
  ["resource-namespace-collisions", "namespace-then-resource"],
  ["resource-namespace-collisions", "resource-then-namespace"],
  ["resource-namespace-collisions", "namespace-shares-record-type"],
  ["resource-namespace-collisions", "local-collision-does-not-publish-constructor"],
  ["token-namespace-collisions", "token-then-namespace"],
  ["token-namespace-collisions", "local-token-collision-does-not-publish-mint"],
  ["prelude-namespace-shadow", "result-alias-collision"],
  ["enum-namespace-recovery", "named-import-retains-enum-type"],
  ["enum-namespace-recovery", "retained-type-has-no-variant-namespace"],
  ["enum-namespace-recovery", "successful-publication-has-variant-namespace"],
] as const;

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
for (const [leaf, id] of cases) {
  const directory = join(import.meta.dir, "../..", leaf);
  const { fixture } = Bun.TOML.parse(await Bun.file(join(directory, "PROVENANCE.toml")).text()) as { fixture: Fixture[] };
  const selected = fixture.find((item) => item.id === id);
  assert.ok(selected, id);
  const files = await Promise.all(selected.files.map(async ({ path, fixture, sha256 }) => {
    const bytes = await Bun.file(join(directory, fixture)).bytes();
    assert.equal(Bun.CryptoHasher.hash("sha256", bytes, "hex"), sha256, path);
    return { path, source: { $hex: Buffer.from(bytes).toString("hex") } };
  }));
  const [entry, ...dependencies] = files;
  assert.equal(entry.path, "main.star");
  const graph = await loadFixtureGraph({
    workspace: true,
    entry_path: entry.path,
    source: entry.source,
    fixture_paths: dependencies.map(({ path }) => path),
    fixture_sources: dependencies.map(({ source }) => source),
  });
  await Bun.write(join(generated, `${id}.json`), JSON.stringify(encodeGraphInput(graph)) + "\n");
  await Bun.write(join(generated, `${id}.toml`), `[inputs]\nPGM = { "$data-file" = "${id}.json" }\n`);
}
