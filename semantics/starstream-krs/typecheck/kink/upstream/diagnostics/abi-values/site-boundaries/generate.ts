import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../../../syntax/module-graph";
import { cases, fixture } from "./fixtures";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const aliased = await Bun.file(fixture("aliased-transition")).text();
const direct = await Bun.file(fixture("direct-transition")).text();
assert.equal(aliased.replace("before.advance()", "x.advance()").replace("after.peek()", "x.peek()"), direct);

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
