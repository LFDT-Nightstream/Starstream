import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../run";
import { entry, fixtureIds, fixtureInputs, runtimeId, type FixtureId } from "./fixture";

export async function generate(loadGraph: typeof loadFixtureGraph = loadFixtureGraph, ids: readonly FixtureId[] = fixtureIds) {
  const generated = join(import.meta.dir, "generated");
  const runtime = join(import.meta.dir, "runtime/generated");
  await Promise.all([generated, runtime].map(path => mkdir(path, { recursive: true })));
  const stringTerm = (value: string) => ({ $string: value });

  for (const id of ids) {
    const graph = await loadGraph(await fixtureInputs(id));
    assert.deepEqual(graph.Modules.entries, [entry(id)]);
    const input = {
      Modules: {
        entries: graph.Modules.entries.map(stringTerm),
        modules: graph.Modules.modules.map(node => {
          if (!("Module" in node)) throw Error("Expected Starstream source in every module");
          return { Module: {
            ...node.Module,
            imports: { $map: node.Module.imports.$map.map(edge => edge.map(stringTerm)) },
          } };
        }),
      },
    };
    await Bun.write(join(generated, id + ".json"), JSON.stringify(input) + "\n");
    await Bun.write(join(generated, id + ".toml"), `[inputs]
PGM = { "$data-file" = "${id}.json" }
`);

    if (id === runtimeId) {
      const checked = elaborateGraph(graph);
      await Bun.write(join(runtime, id + ".json"), JSON.stringify(checked) + "\n");
      await Bun.write(join(runtime, id + ".toml"), `[inputs]
PGM = { "$data-file" = "${id}.json" }
ENTRY = "${entry(id)}"
ACTIONS = [{ RunTest = { module = "${entry(id)}", index = 0 } }]
`);
    }
  }
}

if (import.meta.main) await generate();
