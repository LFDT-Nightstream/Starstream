import { mkdir } from "node:fs/promises";
import { join, resolve } from "node:path";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../../typecheck/run";

type FileInput = { $file: string };
type Fixture = Omit<WorkspaceFixture, "source" | "fixture_sources"> & {
  source: FileInput;
  fixture_sources?: FileInput[];
};
const root = resolve(import.meta.dir, "../../../../../..");
const { program } = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "../FLOW.toml")).text()) as {
  program: { id: string; inputs: Fixture }[];
};
const directory = join(import.meta.dir, "generated");
await mkdir(directory, { recursive: true });
const bytes = async (input: FileInput) => ({
  $hex: Buffer.from(await Bun.file(resolve(root, input.$file)).arrayBuffer()).toString("hex"),
});
for (const { id, inputs } of program) {
  const graph = await loadFixtureGraph({
    ...inputs,
    source: await bytes(inputs.source),
    fixture_paths: inputs.fixture_paths ?? [],
    fixture_sources: await Promise.all((inputs.fixture_sources ?? []).map(bytes)),
  });
  const name = id.split("/").at(-1);
  await Bun.write(join(directory, `${name}.checked.json`), JSON.stringify(elaborateGraph(graph), null, 2) + "\n");
}
