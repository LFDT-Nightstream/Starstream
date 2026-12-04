import { mkdir } from "node:fs/promises";
import { dirname, join } from "node:path";
import { parse } from "smol-toml";
import { packageDirectory } from "../../../krs-run";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { checkedProgram, elaborateGraph } from "../../../typecheck/run";
import { upstreamBlockheightFixture } from "../fixtures";

const sourceFixtures = "interpret/kink/fixtures/execution";
const heightCatalog = Object.fromEntries(upstreamBlockheightFixture.witBindings.$map);
const heightCases = upstreamBlockheightFixture.actions.map((action, index) => ({
  id: index === 0 ? "blockheight-direct" : "blockheight-through-script",
  witness: `Archived KINK execution case starstream-to-wasm/tests/inputs/blockheight.star#${index === 0 ? "direct" : "through-script"}`,
  file: upstreamBlockheightFixture.fixture,
  action,
  replies: upstreamBlockheightFixture.replies.slice(index * 2, index * 2 + 2)
    .map(({ Result }, id) => ({ Result: { ...Result, id } })),
  catalog: heightCatalog,
}));
const controlCases = ["short-circuit", "short-circuit-else-if", "while-scope"].map((id) => ({
  id,
  witness: `Archived KINK execution case semantics/starstream-krs/kink/cases/${id}.star`,
  file: `${sourceFixtures}/${id}.star`,
  action: { CallScript: { name: "example", arguments: [] } },
  replies: [],
  catalog: undefined,
}));
const comparisonCases = [
  "less", "less-equal", "greater", "greater-equal", "integer-comparisons",
  "ordering-operand-order", "ordering-integer-equality",
].map((fixture) => ({
  id: fixture.startsWith("ordering-") ? fixture : `ordering-${fixture}`,
  witness: fixture === "ordering-operand-order"
    ? "Preserve the order of effectful operands and fixed-width integer comparisons"
    : "Compare the existing ordering fixture with the pinned native comparison rules",
  file: `${sourceFixtures}/${fixture}.star`,
  graph: true,
  action: { CallScript: { name: "example", arguments: [] } },
  replies: [],
  catalog: undefined,
}));
const scopedBlocks = [
  { id: "local-value", name: "local_value", arguments: [] },
  { id: "branch-yes", name: "branch_value", arguments: [true] },
  { id: "branch-no", name: "branch_value", arguments: [false] },
  { id: "statement-scope", name: "statement_scope", arguments: [] },
  { id: "explicit-return", name: "explicit_return", arguments: [] },
  { id: "match-update-yes", name: "update_and_continue", arguments: [true], fixture: "match-statements.star" },
  { id: "match-update-no", name: "update_and_continue", arguments: [false], fixture: "match-statements.star" },
  { id: "match-return", name: "return_from_arm", arguments: [true], fixture: "match-statements.star" },
  { id: "match-continue", name: "return_from_arm", arguments: [false], fixture: "match-statements.star" },
].map(({ id, name, arguments: args, fixture = "scoped-block-values.star" }) => ({
  id: `scoped-block-${id}`,
  witness: `Scoped source block in ${name}`,
  file: `${sourceFixtures}/${fixture}`,
  graph: true,
  action: { CallScript: { name, arguments: args } },
  replies: [],
  catalog: undefined,
}));
const variantCases = [["invoice", true], ["waived", false]] as const;
const resumedStorageTrap = {
  id: "resume-storage-trap",
  witness: "Archived KINK execution case semantics/starstream-krs/kink/cases/resume-storage-trap.star",
  file: `${sourceFixtures}/resume-storage-trap.star`,
  graph: true,
  action: { CallScript: { name: "example", arguments: [] } },
  replies: [],
  catalog: undefined,
};
const record = (...fields: unknown[]) => ({ Record: { fields } });
const records = [
  { id: "record-struct-param", file: "../../starstream-to-wasm/tests/inputs/struct_param.star", name: "total_value", value: record(6, 7) },
  { id: "record-field-taxable", file: "interpret/kink/fixtures/values/record-field-selection.star", name: "measure", value: record(7, 5, true) },
  { id: "record-field-nontaxable", file: "interpret/kink/fixtures/values/record-field-selection.star", name: "measure", value: record(7, 5, false) },
  { id: "record-nested-field", file: "interpret/kink/fixtures/values/nominal-record-member.star", name: "read", value: record(record(42)) },
].map(({ id, file, name, value }) => ({
  id,
  file,
  witness: `Read declared fields of the checked record from ${file}`,
  graph: true,
  structuredArguments: true,
  action: { CallScript: { name, arguments: [value] } },
  replies: [],
  catalog: undefined,
}));
const tuple = (...members: unknown[]) => ({ Tuple: { members } });
const products = [
  { id: "product-irrefutable-binding", file: "interpret/kink/fixtures/control-flow/destructures-irrefutable-tuple.star", name: "tuple_sum", args: [] },
  { id: "product-rotated-tuple", file: `${sourceFixtures}/tuple-script-boundary.star`, name: "rotated", args: [tuple(7, true)] },
  { id: "product-nested-tuple", file: `${sourceFixtures}/tuple-script-boundary.star`, name: "nested_tuple", args: [tuple(true, tuple(-4, 33))] },
].map(({ id, file, name, args }) => ({
  id,
  file,
  witness: `Check the original tuple pattern and the result shape in ${file}`,
  graph: true,
  structuredArguments: true,
  action: { CallScript: { name, arguments: args } },
  replies: [],
  catalog: undefined,
}));
const localCalls = [
  { id: "recursive-local-call", file: `${sourceFixtures}/recursive-local-call.star`, name: "example", witness: "Tuple destructuring in recursive frames" },
  { id: "forward-function-call", file: "typecheck/diagnostics-kink/cases/codegen/forward-function-call.star", name: "run", witness: "Module-wide visibility in the original forward-call diagnostic fixture" },
].map(({ id, file, name, witness }) => ({
  id,
  witness,
  file,
  graph: true,
  action: { CallScript: { name, arguments: [] } },
  replies: [],
  catalog: undefined,
}));
const earlyReturn = {
  id: "return-unreachable-tail",
  witness: "Archived native-defect-return-unreachable-tail source fixture and invocation",
  file: `${sourceFixtures}/return-unreachable-tail.star`,
  graph: true,
  action: { CallScript: { name: "skip_remainder", arguments: [41] } },
  replies: [],
  catalog: undefined,
};
const scalarMatches = [
  { id: "scalar-pattern-binding", file: `${sourceFixtures}/scalar-pattern-binding.star`, name: "match_integer", args: [38] },
  { id: "scalar-match-bool-false", file: `${sourceFixtures}/scalar-match-boundary.star`, name: "choose_flag", args: [false] },
  { id: "scalar-match-bool-true", file: `${sourceFixtures}/scalar-match-boundary.star`, name: "choose_flag", args: [true] },
  { id: "scalar-match-unit", file: `${sourceFixtures}/scalar-match-boundary.star`, name: "choose_unit", args: [] },
].map(({ id, file, name, args }) => ({
  id,
  file,
  witness: `Evaluate a scalar match in the checked source ${file}`,
  graph: true,
  action: { CallScript: { name, arguments: args } },
  replies: [],
  catalog: undefined,
}));
const orderedStorage = {
  id: "ordered-utxo-storage",
  file: "integration/kink/ordered-utxo/interleaved-storage.star",
  witness: "Replay the original ordered storage fixture actions on the checked module graph",
  graph: true,
  actions: (parse(await Bun.file(join(packageDirectory, "integration/kink/ordered-utxo/FLOW.toml")).text()) as {
    program: { inputs: { actions: unknown[] } }[];
  }).program[0].inputs.actions,
  replies: [],
  catalog: undefined,
};
const orderedStorageScript = {
  id: "ordered-utxo-script-cleanup",
  file: `${sourceFixtures}/ordered-utxo-storage.star`,
  witness: "Observe cleanup after a script constructs, reads and resumes a locally owned UTXO",
  graph: true,
  action: { CallScript: { name: "run", arguments: [] } },
  replies: [],
  catalog: undefined,
};
const cases = [...heightCases, ...controlCases, ...comparisonCases, ...scopedBlocks, resumedStorageTrap, ...records, ...products, ...localCalls, earlyReturn, ...scalarMatches, orderedStorage, orderedStorageScript, ...variantCases.map(([arm, enabled]) => ({
  id: `match-named-variant-${arm}`,
  witness: `Archived KINK execution case semantics/starstream-krs/kink/parameterized/match-named-variant.star#${arm}`,
  file: "interpret/kink/fixtures/control-flow/match-named-variant.star",
  action: { CallScript: { name: "total", arguments: [enabled] } },
  replies: [],
  catalog: undefined,
})), {
  id: "aggregate-declarations",
  witness: "Execute an ordinary script in a checked module containing record and enum declarations",
  file: `${sourceFixtures}/aggregate-declarations.star`,
  action: { CallScript: { name: "total", arguments: [] } },
  replies: [],
  catalog: undefined,
}, {
  id: "embedded-test-single-file",
  witness: "Ordinary execution with an embedded test in the same source file",
  file: `${sourceFixtures}/test-declarations/with-test.star`,
  action: { CallScript: { name: "helper", arguments: [] } },
  replies: [],
  catalog: undefined,
}];
const selected = Bun.argv.slice(2);
for (const id of selected) {
  if (!cases.some((test) => test.id === id)) throw new Error(`Unknown source execution case ${id}`);
}
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });

const artifacts = new Map<string, unknown>();
for (const test of cases) {
  if (selected.length && !selected.includes(test.id)) continue;
  const source = join(packageDirectory, test.file);
  const graph = "graph" in test ? loadModuleGraph(source) : undefined;
  if (!artifacts.has(source)) artifacts.set(source, graph ? elaborateGraph(graph, test.catalog) : checkedProgram(source, test.catalog));
  const file = `${test.id}.typed.json`;
  const sourceBytes = graph ? Buffer.from(JSON.stringify({
    entry: graph.Modules.entries[0],
    files: await Promise.all(graph.Modules.modules.map(async ({ Module: { id } }) =>
      [id, await Bun.file(join(dirname(source), id)).text()])),
  })) : Buffer.from(await Bun.file(source).arrayBuffer());
  const replies = test.replies.map(({ Result: { id, value } }) => `{ Result = { id = ${id}, value = ${value} } }`);
  const actionsFile = `${test.id}.actions.json`;
  const hasActionFile = "actions" in test || "structuredArguments" in test;
  const actions = hasActionFile
    ? `{ "$data-file" = ${JSON.stringify(actionsFile)} }`
    : `[{ CallScript = { name = ${JSON.stringify(test.action.CallScript.name)}, arguments = ${JSON.stringify(test.action.CallScript.arguments)} } }]`;
  await Promise.all([
    Bun.write(join(generated, file), JSON.stringify(artifacts.get(source))),
    hasActionFile && Bun.write(join(generated, actionsFile), JSON.stringify("actions" in test ? test.actions : [test.action])),
    Bun.write(join(generated, `${test.id}.toml`), `[provenance]
found_by = ${JSON.stringify(test.witness)}
reason = ${JSON.stringify(`Compare ${test.file} with the native compiler and Wasmtime`)}

[inputs]
PGM = { "$data-file" = ${JSON.stringify(file)} }
SOURCE = { "$hex" = ${JSON.stringify(sourceBytes.toString("hex"))} }
ACTIONS = ${actions}
HOST_REPLIES = [${replies.join(", ")}]
`),
  ]);
}
