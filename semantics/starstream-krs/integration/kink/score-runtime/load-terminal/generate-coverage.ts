import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { stringify } from "smol-toml";
import { entry } from "../fixture";
import { checkGraph, liveActions, liveTerminal, pinnedSource, replayActions } from "./guest";

const artifact = await checkGraph(await pinnedSource());
const checkpoint = liveTerminal(artifact).terminal[0].checkpoint;
const replay = replayActions(0, checkpoint);
const { resource, storage } = checkpoint.Checkpoint;
const cases = [
  { name: "fresh-terminal", actions: replay, reason: "Restore actual pre-getter terminal storage and call get_chips." },
  { name: "malformed-terminal-storage", actions: [{ RestoreTerminalResource: { handle: 17, checkpoint: {
    Checkpoint: { resource, storage: { ...storage, mult: true } },
  } } }], reason: "A Boolean cannot restore the multiplier's u64 storage field." },
  { name: "foreign-terminal-owner", actions: [{ RestoreTerminalResource: { handle: 17, checkpoint: {
    Checkpoint: { resource: { Declared: { module: "other.star", kind: "Utxo", name: "ScoreProgress" } }, storage },
  } } }], reason: "The checkpoint names a resource outside the selected contract." },
  { name: "duplicate-terminal-handle", actions: [replay[0], replay[0]],
    reason: "Exercise refusal when the same session handle is restored twice." },
  { name: "retained-live", actions: liveActions, reason: "Run the original full host sequence through terminal getters." },
];
const generated = join(import.meta.dir, "coverage/generated");
await mkdir(generated, { recursive: true });
await Bun.write(join(generated, "score.checked.json"), JSON.stringify(artifact));
for (const { name, actions, reason } of cases) {
  await Bun.write(join(generated, name + ".toml"), stringify({
    provenance: { found_by: "starstream-runtime/tests/score.rs::load", reason },
    inputs: { PGM: { "$data-file": "score.checked.json" }, ENTRY: entry, ACTIONS: actions },
  }));
}
