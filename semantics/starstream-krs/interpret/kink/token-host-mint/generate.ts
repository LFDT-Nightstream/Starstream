import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadFixtureGraph } from "../../../syntax/kink/workspace-fixture";
import { elaborateGraph } from "../../../typecheck/run";
import { declaration, entry, mint, mintAndBurn, mintTarget, burnTarget, pinnedSource } from "./fixture";

const directory = join(import.meta.dir, "generated");
await mkdir(directory, { recursive: true });
const graph = await loadFixtureGraph({
  entry_path: entry, source: { $hex: pinnedSource().toString("hex") },
  fixture_paths: [], fixture_sources: [], workspace: false,
});
const checked = elaborateGraph(graph) as { Modules: { entries: string[]; modules: unknown[] } };
const foreignModule = "foreign.star";
// A second checked contract publishes the same declaration under its own module identity.
const originalModule = checked.Modules.modules[0];
const foreign = JSON.parse(JSON.stringify(originalModule).replaceAll(entry, foreignModule));
const workspace = { Modules: { entries: [entry, foreignModule], modules: [originalModule, foreign] } };
const cases = [
  { id: "mint", invocations: [mint()] },
  { id: "my-mint", invocations: mintAndBurn },
  { id: "missing-mint", invocations: [mint(declaration("TokenMint", "MyToken::missing"))] },
  { id: "burn-kind", invocations: [mint(burnTarget)] },
  { id: "invalid-arguments", invocations: [mint(mintTarget, [1])] },
  { id: "foreign-mint", invocations: [mint(declaration("TokenMint", "MyToken::my_mint", foreignModule))], foreign: true },
];
await Promise.all([
  Bun.write(join(directory, "checked.json"), JSON.stringify(checked)),
  Bun.write(join(directory, "workspace.json"), JSON.stringify(workspace)),
]);
for (const { id, invocations, foreign } of cases) {
  await Bun.write(join(directory, `${id}.json`), JSON.stringify(invocations));
  const provenance = id === "my-mint" ? `[provenance]
found_by = "starstream-runtime/tests/token_mint_burn.rs::my_mint"
reason = "Execute the original host mint, expose the token's saved storage, and burn its returned handle."

` : "";
  await Bun.write(join(directory, `${id}.toml`), `${provenance}[inputs]
PGM = { "$data-file" = ${JSON.stringify(foreign ? "workspace.json" : "checked.json")} }
ENTRY = ${JSON.stringify(entry)}
ACTIONS = { "$data-file" = ${JSON.stringify(`${id}.json`)} }
`);
}
