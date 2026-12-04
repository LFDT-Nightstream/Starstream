import assert from "node:assert/strict";
import { join } from "node:path";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";

type BodyCase = { id: string; text: string };

export async function bodyCases() {
  const { program } = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "programs.toml")).text()) as { program: BodyCase[] };
  return program;
}

export function bodyInput({ id, text }: BodyCase) {
  return {
    entry_path: `${id}.star`, source: { $hex: Buffer.from(text).toString("hex") },
    fixture_paths: [], fixture_sources: [], workspace: false,
  };
}

if (import.meta.main) {
  for (const item of await bodyCases()) {
    const { entry_path } = bodyInput(item);
    const graph = await loadFixtureGraph(bodyInput(item));
    assert.deepEqual(graph.Modules.entries, [entry_path]);
    const input = { Modules: { modules: graph.Modules.modules, entries: [{ $string: entry_path }] } };
    await Bun.write(join(import.meta.dir, `generated/${item.id}.json`), JSON.stringify(input) + "\n");
    await Bun.write(join(import.meta.dir, `generated/${item.id}.toml`), `[inputs]\nPGM = { "$data-file" = "${item.id}.json" }\n`);
  }
}
