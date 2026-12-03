import { deepStrictEqual, ok, strictEqual } from "node:assert";
import { join } from "node:path";
import { loadFixtureGraph } from "../../../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../../../run";

const codes = new Map([
  ["unbound-name", "E0001"],
  ["not-callable", "E0029"],
  ["emit-not-required", "E0038"],
  ["emit-required", "E0039"],
  ["wrong-call-keyword", "E0040"],
]);

const { protocol, inputs } = JSON.parse(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { source: { $hex: string }; entry_path: string };
};
strictEqual(protocol, "kink-implementation/6");

function nativeOutcome() {
  const result = Bun.spawnSync([join(import.meta.dir, "../.native-oracle")], {
    stdin: Buffer.from(inputs.source.$hex, "hex"),
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const answer = JSON.parse(result.stdout.toString()) as { phase: string; codes?: string[] };
  if (answer.phase === "accepted") return { phase: answer.phase };
  strictEqual(answer.phase, "type-rejected");
  strictEqual(answer.codes?.length, 1, "Expected one native type checker error");
  return { phase: answer.phase, codes: answer.codes };
}

async function krsOutcome() {
  const graph = await loadFixtureGraph({
    ...inputs,
    workspace: false,
    fixture_paths: [],
    fixture_sources: [],
  });
  const outcome = checkGraph(graph);
  if (outcome.class === "finished") {
    deepStrictEqual(outcome.cells.module_diagnostics, []);
    ok(outcome.cells.typed_module_graph, "Expected an accepted checked module graph");
    return { phase: "accepted" };
  }
  strictEqual(outcome.class, "refused");
  deepStrictEqual(outcome.cells.module_diagnostics, [
    { Body: { module: inputs.entry_path, reason: outcome.reason } },
  ]);
  const code = codes.get(outcome.reason ?? "");
  ok(code, `Unexpected checker refusal ${outcome.reason}`);
  return { phase: "type-rejected", codes: [code] };
}

const outcome = Bun.argv[2] === "--native" ? nativeOutcome() : await krsOutcome();
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(outcome) }, readings: [] }));
