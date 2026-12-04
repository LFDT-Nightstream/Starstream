import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkGraph } from "../../run";

type Input = Pick<WorkspaceFixture, "entry_path" | "source">;
type Observation = { phase: "accepted" } | { phase: "type-rejected"; code: string };

const codes: Readonly<Record<string, string>> = {
  "constructor-explicit-result": "E0043",
  "unknown-parameter-type": "E0011",
  "function-already-defined": "E0013",
  "utxo-public-method-name-conflict": "E0002",
};

function native(request: string): Observation {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const run = Bun.spawnSync([oracle, "--graph-check"], { stdin: Buffer.from(request) });
  assert.equal(run.exitCode, 0, run.stderr.toString());
  const result = JSON.parse(run.stdout.toString()) as { end: string; refused?: { reason: string } };
  if (result.end === "final") return { phase: "accepted" };
  assert.equal(result.end, "rejected");
  const first = result.refused?.reason.split("|")[0];
  const category = first?.match(/^type:entry:(E[0-9]{4})$/);
  assert.ok(category, `Expected a native checker diagnostic, got ${first}`);
  return { phase: "type-rejected", code: category[1] };
}

async function model(fixture: Input): Promise<Observation> {
  const checked = checkGraph(await loadFixtureGraph({
    ...fixture, fixture_paths: [], fixture_sources: [], workspace: false,
  }));
  if (checked.class === "finished") {
    assert.equal(checked.cells.outcome, "completed");
    assert.ok(checked.cells.typed_module_graph, "Expected the checked module artifact");
    return { phase: "accepted" };
  }
  assert.equal(checked.class, "refused");
  assert.equal(checked.cells.outcome, "rejected");
  const reason = checked.reason ?? "";
  const code = codes[reason];
  assert.ok(code, `Unexpected constructor diagnostic ${reason}`);
  if (code === "E0011" || code === "E0013") {
    const first = (checked.cells.module_diagnostics as { Signature?: { module: string; name: string; reason: string } }[])[0];
    assert.deepEqual(first.Signature, { module: fixture.entry_path, name: "start", reason });
  }
  return { phase: "type-rejected", code };
}

const request = await Bun.stdin.text();
const { protocol, inputs } = JSON.parse(request) as { protocol: string; inputs: Input };
assert.equal(protocol, "kink-implementation/6");
const mode = Bun.argv[2];
assert.ok(mode === "native" || mode === "krs");
const observation = mode === "native" ? native(request) : await model(inputs);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(observation) }, readings: [] }));
