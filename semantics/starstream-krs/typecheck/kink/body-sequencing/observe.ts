import assert from "node:assert/strict";
import { join } from "node:path";
import { withWorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { nativeDiagnosticCategory } from "../native-diagnostic";
import { bodyCases, bodyInput } from "./fixtures";

type Entry = string | { $string: string };
const request = await Bun.stdin.json() as { protocol: string; inputs: { graph: { Modules: { entries: Entry[] } } } };
assert.equal(request.protocol, "kink-implementation/6");
const [entry] = request.inputs.graph.Modules.entries;
const name = typeof entry === "string" ? entry : entry.$string;
const item = (await bodyCases()).find(({ id }) => `${id}.star` === name);
assert.ok(item, name);
const oracle = Bun.env.STARSTREAM_MODULE_CHECK_ORACLE ?? join(import.meta.dir, ".native-check-oracle");
const result = await withWorkspaceFixture(bodyInput(item), (_root, entry) => {
  const process = Bun.spawnSync([oracle, entry]);
  assert.equal(process.exitCode, 0, process.stderr.toString());
  return JSON.parse(process.stdout.toString());
});
if (result.end === "final") {
  console.log(JSON.stringify(result));
} else {
  const reason = nativeDiagnosticCategory(result, {
    E0002: "duplicate-local",
    E0003: "assignment-mismatch",
    E0009: "return-mismatch",
    E0056: "tuple-pattern-shape",
    E0057: "refutable-let-pattern",
    E0061: "resume-outside-method",
  });
  console.log(JSON.stringify({ end: "rejected", refused: { end: "crate::module_graph::reject", reason }, readings: [] }));
}
