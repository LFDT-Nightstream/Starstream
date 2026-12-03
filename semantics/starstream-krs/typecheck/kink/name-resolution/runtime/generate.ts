import { loadFixtureGraph } from "../../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../run";
import { sourceBundle } from "./source";

const { entry, files: [[, main], [helperPath, helper]] } = await sourceBundle();
const encode = (source: string) => ({ $hex: Buffer.from(source).toString("hex") });
const graph = await loadFixtureGraph({
  entry_path: entry, workspace: true, source: encode(main),
  fixture_paths: [helperPath], fixture_sources: [encode(helper)],
});
await Bun.write(new URL("./checked.json", import.meta.url), JSON.stringify(elaborateGraph(graph)));
