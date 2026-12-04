import assert from "node:assert/strict";
import { join } from "node:path";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";

const fixtures = [
  "empty-public-parameters",
  "explicit-result-unknown-parameter",
  "duplicate-formal-written-unit",
  "duplicate-formal-unknown-result",
];

for (const name of fixtures) {
  const entry = `${name}.star`;
  const source = await Bun.file(join(import.meta.dir, "../fixtures", entry)).bytes();
  const graph = await loadFixtureGraph({
    entry_path: entry,
    source: { $hex: Buffer.from(source).toString("hex") },
    fixture_paths: [],
    fixture_sources: [],
    workspace: false,
  });
  assert.deepEqual(graph.Modules.entries, [entry]);
  const input = { Modules: { modules: graph.Modules.modules, entries: [{ $string: entry }] } };
  await Bun.write(join(import.meta.dir, `generated/${name}.json`), JSON.stringify(input) + "\n");
  await Bun.write(join(import.meta.dir, `generated/${name}.toml`),
    `[inputs]\nPGM = { "$data-file" = "${name}.json" }\n`);
}
