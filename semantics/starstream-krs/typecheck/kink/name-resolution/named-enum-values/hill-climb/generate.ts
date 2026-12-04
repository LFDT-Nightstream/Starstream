import assert from "node:assert/strict";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { loadModuleGraph } from "../../../../../syntax/module-graph";

const cases = {
  "named-event": { outcome: "completed", reason: "", class: "finished" },
  "named-effect": { outcome: "completed", reason: "", class: "finished" },
  "hidden-old-event": { outcome: "rejected", reason: "unknown-event", class: "refused" },
  "duplicate-value-and-namespace": { outcome: "rejected", reason: "duplicate-import-binding", class: "refused" },
};
const generated = join(import.meta.dir, "generated");
const bundle = join(import.meta.dir, "../fixtures");
const provider = await Bun.file(join(bundle, "defs.star")).bytes();
const stringTerm = ($string: string) => ({ $string });
await mkdir(generated, { recursive: true });

for (const [id, expected] of Object.entries(cases)) {
  const root = await mkdtemp(join(tmpdir(), "starstream-enum-values-"));
  try {
    await Bun.write(join(root, "main.star"), await Bun.file(join(bundle, id + ".star")).bytes());
    await Bun.write(join(root, "defs.star"), provider);
    const { Modules: { entries, modules } } = loadModuleGraph(join(root, "main.star"));
    assert.deepEqual(entries, ["main.star"]);
    assert.deepEqual(modules.map(node => "Module" in node && node.Module.id), ["defs.star", "main.star"]);
    const graph = {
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
    await Bun.write(join(generated, id + ".json"), JSON.stringify(graph) + "\n");
    await Bun.write(join(generated, id + ".toml"), `[inputs]
PGM = { "$data-file" = "${id}.json" }

[expect]
halt = "stuck"
class = ${JSON.stringify(expected.class)}
compare = ["outcome", "reason"]

[expect.cells]
outcome = ${JSON.stringify(expected.outcome)}
reason = ${JSON.stringify(expected.reason)}
`);
  } finally {
    await rm(root, { recursive: true, force: true });
  }
}
