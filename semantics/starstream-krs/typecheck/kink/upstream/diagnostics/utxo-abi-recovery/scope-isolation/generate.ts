import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../../../syntax/module-graph";
import { cases, fixture } from "./fixtures";

export async function generate(loadGraph: typeof loadModuleGraph = loadModuleGraph) {
  const generated = join(import.meta.dir, "generated");
  await mkdir(generated, { recursive: true });
  const [failed, valid] = await Promise.all(cases.map(id => Bun.file(fixture(id)).text()));
  const missing = "impl Required { }";
  const implementation = "impl Required {\n        fn expected() { }\n    }";
  assert.equal(failed.split(missing).length, 2);
  assert.equal(failed.replace(missing, implementation), valid);
  for (const id of cases) {
    const { Modules: { modules, entries } } = loadGraph(fixture(id));
    assert.deepEqual(entries, [id + ".star"]);
    assert.equal(modules.length, 1);
    assert.ok("Module" in modules[0] && modules[0].Module.imports.$map.length === 0);
    const graph = { Modules: { modules, entries: entries.map($string => ({ $string })) } };
    await Bun.write(join(generated, id + ".json"), JSON.stringify(graph) + "\n");
    await Bun.write(join(generated, id + ".toml"), `[inputs]
PGM = { "$data-file" = "${id}.json" }
`);
  }
}

if (import.meta.main) await generate();
