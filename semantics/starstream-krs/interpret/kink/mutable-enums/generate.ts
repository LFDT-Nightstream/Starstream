import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { checkGraph } from "../../../typecheck/run";
import { cases, target } from "./fixtures";

const generated = join(import.meta.dir, "generated");
const caseDirectory = join(generated, "cases");
await mkdir(caseDirectory, { recursive: true });

function check(entry: string) {
  return checkGraph(loadModuleGraph(join(import.meta.dir, "fixtures", entry)));
}

type TaggedNode = Record<string, unknown>;

function terms(value: unknown, tag: string): TaggedNode[] {
  if (!value || typeof value !== "object") return [];
  return Object.entries(value).flatMap(([key, field]) => key === tag ? [field as TaggedNode, ...terms(field, tag)] : terms(field, tag));
}

for (const entry of new Set(cases.map(({ entry }) => entry))) {
  const checked = check(entry);
  assert.equal(checked.class, "finished", String(checked.reason));
  assert.equal(checked.cells.outcome, "completed");
  const artifact = checked.cells.typed_module_graph;
  const scripts = terms(artifact, "Script");
  assert.equal(scripts.length, 1);
  assert.equal(scripts[0].name, target);
  const [local, ...otherLocals] = terms(scripts[0].body, "LetValue");
  assert.equal(otherLocals.length, 0);
  assert.equal(local?.name, "state");
  assert.equal(local.mutable, true);
  const [empty, full] = entry === "option.star" ? ["None", "Some"] : ["Empty", "Full"];
  const ty = { Enum: { representation: entry === "option.star" ? "Option" : "Variant", variants: [
    { Case: { name: empty, payload: "Unit" } },
    { Case: { name: full, payload: { Tuple: { members: { More: { head: "I64", rest: "End" } } } } } },
  ] } };
  const absent = { Variant: { index: 0, fields: [], ty } };
  assert.deepEqual(local.ty, ty);
  assert.deepEqual(local.value, absent);
  const writes = terms(local.next, "Assign").map(({ slot, value }) => ({ slot, value }));
  assert.deepEqual(writes, [
    { slot: local.slot, value: { Variant: { index: 1, fields: [{ Integer: { ty: "I64", value: entry === "option.star" ? 7 : 42 } }], ty } } },
    ...(entry === "user-enum.star" ? [{ slot: local.slot, value: absent }] : []),
  ]);
  const [match] = terms(local.next, "MatchVariants");
  assert.deepEqual(match?.subject, { ValueLocal: { slot: local.slot, ty } });
  await Bun.write(join(generated, `${entry}.json`), JSON.stringify(artifact));
}

for (const [entry, reason] of [["open-option.star", "body-form"], ["stored-option.star", "storage-field-type"]]) {
  const checked = check(entry);
  assert.equal(checked.class, "refused", entry);
  assert.equal(checked.cells.reason, reason, entry);
}

for (const { id, entry, arguments: args, result } of cases) {
  await Bun.write(join(caseDirectory, `${id}.toml`), `[provenance]
found_by = "authored closed-enum local control"
reason = "Read back the assigned closed enum through pattern matching"

[inputs]
PGM = { "$data-file" = "../${entry}.json" }
ENTRY = "${entry}"
ACTIONS = [{ CallExport = { name = "${target}", arguments = ${JSON.stringify(args)} } }]

[expect]
halt = "stuck"
class = "finished"
compare = ["outcome", "guest_outcome"]

[expect.cells]
outcome = "completed"
guest_outcome = { Returned = { ty = "I64", value = ${result}, resources = {} } }
`);
}
