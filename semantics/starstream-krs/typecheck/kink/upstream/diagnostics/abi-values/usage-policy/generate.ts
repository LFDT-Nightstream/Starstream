import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../../../syntax/module-graph";
import { cases, fixture } from "./fixtures";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const source = (id: string) => Bun.file(fixture(id)).text();
const [renamed, shadowed, one, two] = await Promise.all([
  source("alias-after"), source("alias-same-spelling"), source("loop-one-site"), source("loop-two-sites"),
]);
assert.equal(renamed.replace("let view", "let x").replace("view.foo()", "x.foo()"), shadowed);
assert.equal(one.replace("            x.foo();\n", "            x.foo();\n            x.foo();\n"), two);
for (const id of cases) {
  const { Modules: { modules, entries } } = loadModuleGraph(fixture(id));
  assert.deepEqual(entries, [id + ".star"]);
  assert.equal(modules.length, 1);
  assert.ok("Module" in modules[0] && modules[0].Module.imports.$map.length === 0);
  const graph = { Modules: { modules, entries: entries.map($string => ({ $string })) } };
  await Bun.write(join(generated, id + ".json"), JSON.stringify(graph) + "\n");
  await Bun.write(join(generated, id + ".toml"), `[inputs]
PGM = { "$data-file" = "${id}.json" }
`);
}
