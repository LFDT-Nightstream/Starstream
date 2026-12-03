import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadFixtureGraph } from "../../../../../syntax/kink/workspace-fixture";

const fixture = async (part: "main" | "helper") => ({
  $hex: Buffer.from(await Bun.file(join(import.meta.dir, "..", "fixtures", `retained-record-panic-${part}.star`)).bytes()).toString("hex"),
});

export async function nativeInputs() {
  return { workspace: true, entry_path: "main.star", source: await fixture("main"),
    fixture_paths: ["helper.star"], fixture_sources: [await fixture("helper")] };
}

if (import.meta.main) {
  const graph = await loadFixtureGraph(await nativeInputs());
  const string = (value: string) => ({ $string: value });
  const generated = join(import.meta.dir, "generated");
  await mkdir(generated, { recursive: true });
  const { entries, modules } = graph.Modules;
  await Bun.write(join(generated, "graph.json"), JSON.stringify({ Modules: {
    entries: entries.map(string),
    modules: modules.map((node) => {
      if (!("Module" in node)) throw Error("Expected an original source module");
      const { imports, ...module } = node.Module;
      return { Module: { ...module, imports: { $map: imports.$map.map(([path, target]) => [string(path), string(target)]) } } };
    }),
  } }));
  await Bun.write(join(generated, "retained-record-panic.toml"), `[inputs]
PGM = { "$data-file" = "graph.json" }

[provenance]
found_by = "Native declaration recovery audit"
reason = "Preserve the declared Kept type while reporting the neighboring callable signature error."
`);
}
