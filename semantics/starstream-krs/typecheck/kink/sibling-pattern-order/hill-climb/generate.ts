import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../syntax/module-graph";

const id = "literal-before-shape";
const path = join(import.meta.dir, "../fixtures/" + id + ".star");
const { Modules: { entries, modules } } = loadModuleGraph(path);
assert.deepEqual(entries, [id + ".star"]);
assert.equal(modules.length, 1);
const module = modules[0]!;
assert.ok("Module" in module);
assert.equal(module.Module.id, id + ".star");
assert.deepEqual(module.Module.imports.$map, []);
const graph = { Modules: { entries: entries.map($string => ({ $string })), modules } };
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
await Bun.write(join(generated, id + ".json"), JSON.stringify(graph) + "\n");
await Bun.write(join(generated, id + ".toml"), `[inputs]
PGM = { "$data-file" = "${id}.json" }

[expect]
halt = "stuck"
class = "refused"
compare = ["outcome", "reason"]

[expect.cells]
outcome = "rejected"
reason = "pattern-literal-type-mismatch"
`);
