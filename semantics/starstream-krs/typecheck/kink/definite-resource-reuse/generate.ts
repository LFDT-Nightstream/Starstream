import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { basename, join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import type { ParseModuleSource } from "../../../syntax/module-graph";

const destination = join(import.meta.dir, "generated");
await mkdir(destination, { recursive: true });
const executable = Bun.env.STARSTREAM_KRS_LOCATED_PARSER;
const ir = Bun.env.STARSTREAM_KRS_PARSE_IR;
const parse: ParseModuleSource | undefined = executable && ir ? (path, module) => {
  const child = Bun.spawnSync([executable, ir, module], { stdin: Bun.file(path) });
  assert.equal(child.exitCode, 0, child.stderr.toString());
  return JSON.parse(child.stdout.toString()).ast;
} : undefined;
for await (const path of new Bun.Glob("*.star").scan({ cwd: join(import.meta.dir, "fixtures"), absolute: true })) {
  const name = basename(path, ".star");
  const { Modules } = loadModuleGraph(path, undefined, parse);
  assert.deepEqual(Modules.entries, [name + ".star"]);
  assert.equal(Modules.modules.length, 1);
  await Bun.write(join(destination, name + ".json"), JSON.stringify({
    Modules: { ...Modules, entries: Modules.entries.map($string => ({ $string })) },
  }) + "\n");
  const expectation = name === "resume-before-same-binding" ? `
[expect]
halt = "stuck"
class = "refused"
compare = ["outcome", "reason"]

[expect.cells]
outcome = "rejected"
reason = "consumed-resource-reuse"
` : "";
  await Bun.write(join(destination, name + ".toml"), `[inputs]
PGM = { "$data-file" = "${name}.json" }
${expectation}`);
}
