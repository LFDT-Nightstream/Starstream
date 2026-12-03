import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { fixtureInputs, selectors, workspace } from "./fixture";

const { loadFixtureGraph } = await import(join(workspace, "syntax/kink/workspace-fixture.ts")) as
  typeof import("../../../../../syntax/kink/workspace-fixture");
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const stringTerm = (value: string) => ({ $string: value });

for (const selector of selectors) {
  const { Modules: { entries, modules } } = await loadFixtureGraph(await fixtureInputs(selector));
  assert.deepEqual(entries, ["main.star"]);
  const input = {
    Modules: {
      entries: entries.map(stringTerm),
      modules: modules.map(node => {
        assert.ok("Module" in node);
        return { Module: {
          ...node.Module,
          imports: { $map: node.Module.imports.$map.map(edge => edge.map(stringTerm)) },
        } };
      }),
    },
  };
  await Bun.write(join(generated, selector + ".json"), JSON.stringify(input) + "\n");
  await Bun.write(join(generated, selector + ".toml"),
    `[inputs]\nPGM = { "$data-file" = "${selector}.json" }\n`);
}
