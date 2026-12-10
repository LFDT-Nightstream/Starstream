import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { amount, burn, entry, id, pinnedSource, token } from "./fixture";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
const artifact = elaborateGraph(await loadFixtureGraph({
  entry_path: entry, source: { $hex: pinnedSource().toString("hex") },
  fixture_paths: [], fixture_sources: [], workspace: false,
}));
await Promise.all([
  Bun.write(join(generated, "program.json"), JSON.stringify(artifact)),
  Bun.write(join(generated, "actions.json"), JSON.stringify([{ BurnToken: { id, target: burn, arguments: [] } }])),
  Bun.write(join(generated, "inputs.json"), JSON.stringify([{
    Declared: { id, declaration: token, storage: { total: amount }, owner: "Detached" },
  }])),
  Bun.write(join(generated, "host-load-and-burn.toml"), `[inputs]
PGM = { "$data-file" = "program.json" }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = { "$data-file" = "actions.json" }
TOKEN_INPUTS = { "$data-file" = "inputs.json" }
`),
]);
