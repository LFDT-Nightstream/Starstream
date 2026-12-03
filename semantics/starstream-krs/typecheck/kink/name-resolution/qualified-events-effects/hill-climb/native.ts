import assert from "node:assert/strict";
import { join } from "node:path";
import { isDeepStrictEqual } from "node:util";
import { fixtureInputs, selectors, workspace } from "./fixture";

const request = await Bun.stdin.json();
assert.equal(request.protocol, "kink-implementation/6");
function normalizeGraphTerms(value: unknown): unknown {
  if (value === null || typeof value !== "object") return value;
  if (Array.isArray(value)) return value.map(normalizeGraphTerms);
  if ("$string" in value && Object.keys(value).length === 1) return value.$string;
  if ("$map" in value && Object.keys(value).length === 1 && Array.isArray(value.$map)) {
    return Object.fromEntries(value.$map.map(([key, entry]) => {
      const name = normalizeGraphTerms(key);
      assert.equal(typeof name, "string");
      return [name, normalizeGraphTerms(entry)];
    }));
  }
  return Object.fromEntries(Object.entries(value).map(([key, entry]) => [key, normalizeGraphTerms(entry)]));
}

const incoming = normalizeGraphTerms(request.inputs.graph);
const graphs = await Promise.all(selectors.map(async selector => {
  const graph = await Bun.file(join(import.meta.dir, "generated", selector + ".json")).json();
  return { selector, graph: normalizeGraphTerms(graph) };
}));
const matches = graphs.filter(({ graph }) => isDeepStrictEqual(incoming, graph));
assert.equal(matches.length, 1, "Expected one of the exact source-derived graphs");

const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(workspace, "target/debug/starstream-native-oracle");
const result = Bun.spawnSync([oracle, "--graph-check"], {
  stdin: Buffer.from(JSON.stringify({ protocol: request.protocol, inputs: await fixtureInputs(matches[0].selector) })),
  stderr: "pipe", stdout: "pipe",
});
assert.equal(result.exitCode, 0, result.stderr.toString());
process.stdout.write(result.stdout);
