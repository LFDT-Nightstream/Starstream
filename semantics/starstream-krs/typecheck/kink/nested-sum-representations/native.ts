import assert from "node:assert/strict";
import { join } from "node:path";
import { nativeOracle } from "../../../typed-ast/kink/coordination-signatures/fixture";
import { checksum, fixtures, generated, sourcePath } from "./fixture";

type GraphString = string | { $string: string };
type Graph = { Modules: { entries: GraphString[]; modules: { Module: { id: GraphString; source: unknown } }[] } };
const request = await Bun.stdin.json() as { protocol: string; inputs: { graph: Graph } };
assert.equal(request.protocol, "kink-implementation/6");

const text = (value: GraphString) => typeof value === "string" ? value : value.$string;
const { entries, modules } = request.inputs.graph.Modules;
assert.equal(entries.length, 1);
assert.equal(modules.length, 1);
const entry = text(entries[0]);
const id = fixtures.find(id => id + ".star" === entry);
assert.ok(id, entry);
assert.equal(text(modules[0].Module.id), entry);
const prepared = await Bun.file(join(generated, id + ".json")).json() as Graph;
assert.deepEqual(modules[0].Module.source, prepared.Modules.modules[0].Module.source);

const source = await Bun.file(sourcePath(id)).bytes();
assert.equal(checksum(source), (await Bun.file(join(generated, id + ".sha256")).text()).trim(), id);
const observed = Bun.spawnSync([nativeOracle, "--typecheck"], { stdin: source });
assert.equal(observed.exitCode, 0, observed.stderr.toString());

const result = JSON.parse(observed.stdout.toString()) as {
  phase: "accepted" | "type-rejected";
  diagnostics: { code: string; rendered: string }[];
};
if (result.phase === "accepted") {
  assert.deepEqual(result.diagnostics, []);
  console.log(JSON.stringify({ end: "final", cells: { outcome: "completed" }, readings: [] }));
} else {
  assert.equal(result.phase, "type-rejected");
  assert.deepEqual(result.diagnostics.map(({ code }) => code), ["E0008"]);
  console.log(JSON.stringify({
    end: "rejected", refused: { end: "crate::module_graph::reject" },
    readings: [], message: result.diagnostics[0].rendered,
  }));
}
