import { dirname, join, resolve } from "node:path";
import type { WorkspaceFixture } from "../../../../../../syntax/kink/workspace-fixture";

type Path = { $file: string };
type Fixture = { entry_path: string; source: Path; fixture_paths: string[]; fixture_sources: Path[]; workspace: boolean };
const project = resolve(import.meta.dir, "../../../../../..");
const repository = resolve(project, "../..");
const { loadFixtureGraph }: typeof import("../../../../../../syntax/kink/workspace-fixture") =
  await import(join(Bun.env.STARSTREAM_SOURCE_MODEL ?? project, "syntax/kink/workspace-fixture.ts"));
const flow = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "../FLOW.toml")).text()) as { program: { id: string; inputs: Fixture }[] };
const order = flow.program.find(row => row.id === "ordered-same-spelling");
if (!order) throw Error("Missing ordered ABI exposure in the parent corpus");
const filenames = ["ordered-same-spelling", "two-aliases-same-declaration", "imported-empty-marker"];
const selected = flow.program.filter(({ id }) => filenames.includes(id));
if (selected.length !== filenames.length) throw Error("Missing exposure control case");
selected.push({ id: "known-unimplemented-other-owner", inputs: { ...order.inputs,
  source: { $file: join(dirname(order.inputs.source.$file), "known-unimplemented-other-owner.star") },
} });
const bytes = async (source: Path) => ({ $hex: Buffer.from(await Bun.file(join(repository, source.$file)).bytes()).toString("hex") });
const stringTerm = (value: string) => ({ $string: value });
for (const { id, inputs } of selected) {
  const fixture: WorkspaceFixture = { ...inputs, source: await bytes(inputs.source),
    fixture_sources: await Promise.all(inputs.fixture_sources.map(bytes)) };
  const { Modules } = await loadFixtureGraph(fixture);
  const artifact = { Modules: {
    entries: Modules.entries.map(stringTerm),
    modules: Modules.modules.map(node => {
      if (!("Module" in node)) throw Error("Expected a source dependency in the exposure fixture");
      return { Module: { ...node.Module, imports: { $map: node.Module.imports.$map.map(edge => edge.map(stringTerm)) } } };
    }),
  } };
  const path = join(import.meta.dir, "generated", id);
  await Bun.write(path + ".json", JSON.stringify(artifact) + "\n");
  await Bun.write(path + ".toml", `[inputs]\nPGM = { "$data-file" = "${id}.json" }\n`);
}
