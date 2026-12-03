import { deepStrictEqual, strictEqual } from "node:assert";
import { join } from "node:path";
import { entry } from "../fixture";
import { observeTerminal, pinnedSource } from "./guest";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string };
};
strictEqual(protocol, "kink-implementation/6");
strictEqual(inputs.entry_path, entry);
const source = Buffer.from(inputs.source.$hex, "hex");
deepStrictEqual(source, await pinnedSource(), "Expected the exact pinned score source");

function nativeObservation() {
  const result = Bun.spawnSync([join(import.meta.dir, ".native-oracle")], { stdin: source });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  return JSON.parse(result.stdout.toString());
}

const observation = Bun.argv[2] === "--native" ? nativeObservation() : await observeTerminal(source);
const diagnostic = JSON.stringify(observation, (_key, value) => {
  if (value === null || typeof value !== "object" || Array.isArray(value)) return value;
  return Object.fromEntries(Object.keys(value).sort().map(key => [key, value[key]]));
});
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
