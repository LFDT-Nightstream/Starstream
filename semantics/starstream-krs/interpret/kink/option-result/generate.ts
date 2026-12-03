import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join, resolve } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";
import { cases, entry, revision, snapshotPath, sourcePath, target } from "./fixture";

const repository = Bun.env.STARSTREAM_REPOSITORY ?? resolve(packageDirectory, "../..");
const generated = join(import.meta.dir, "generated");
const caseDirectory = join(generated, "cases");
await mkdir(caseDirectory, { recursive: true });

function pinned(file: string) {
  const capture = Bun.spawnSync(["git", "show", `${revision}:${file}`], { cwd: repository });
  assert.equal(capture.exitCode, 0, capture.stderr.toString());
  return capture.stdout;
}

const source = pinned(sourcePath);
const file = join(generated, entry);
await Bun.write(file, source);
type Definition = { result: unknown; name: string; body: unknown; parameters: unknown[] };
type Module = { id: string; program: { Definitions: { definitions: { Script?: Definition; Helper?: Definition }[] } } };
type CheckedGraph = { Modules: { entries: string[]; modules: { Module: Module }[] } };
const artifact = elaborateGraph(loadModuleGraph(file)) as CheckedGraph;
assert.deepEqual(artifact.Modules.entries, [entry]);
assert.equal(artifact.Modules.modules.length, 1);
const { Module } = artifact.Modules.modules[0];
assert.equal(Module.id, entry);
const definitions = Module.program.Definitions.definitions;

function tuplePayload(head: string) {
  return { Tuple: { members: { More: { head, rest: "End" } } } };
}
const option = { Enum: { representation: "Option", variants: [
  { Case: { name: "None", payload: "Unit" } },
  { Case: { name: "Some", payload: tuplePayload("I64") } },
] } };
const result = { Enum: { representation: "Result", variants: [
  { Case: { name: "Ok", payload: tuplePayload("I64") } },
  { Case: { name: "Err", payload: tuplePayload("Bool") } },
] } };
const i64 = [{ Integer: { ty: "I64", value: 42 } }];
const constructors = [
  { name: "make_some", ty: option, index: 1, fields: i64 },
  { name: "make_none", ty: option, index: 0, fields: [] },
  { name: "make_ok", ty: result, index: 0, fields: i64 },
  { name: "make_err", ty: result, index: 1, fields: [{ Boolean: { value: false } }] },
];
for (const { name, ty, index, fields } of constructors) {
  const helper = definitions.find(({ Helper }) => Helper?.name === name)?.Helper;
  assert.ok(helper, `Missing checked helper ${name}`);
  assert.deepEqual(helper.result, ty, name);
  assert.deepEqual(helper.body, { Tail: { value: { Variant: { index, fields, ty } } } }, name);
}
const script = definitions.find(({ Script }) => Script?.name === target)?.Script;
assert.ok(script);
assert.equal(script.result, "Unit");
assert.deepEqual(script.parameters, [
  { Value: { name: "x", slot: 0, ty: { Record: { fields: [{ Named: { name: "x", ty: option } }] } } } },
  { Value: { name: "y", slot: 1, ty: result } },
]);

const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const request = { protocol: "kink-implementation/6", inputs: {
  entry_path: entry, source: { $hex: source.toString("hex") }, fixture_paths: [], fixture_sources: [], workspace: false,
} };
const compiled = Bun.spawnSync([oracle, "--core-wasm"], { stdin: Buffer.from(JSON.stringify(request)) });
assert.equal(compiled.exitCode, 0, compiled.stderr.toString());
const reply = JSON.parse(compiled.stdout.toString()) as { end: string; cells: { wat: Record<string, string> } };
assert.equal(reply.end, "final");
const modules = Object.values(reply.cells.wat);
assert.equal(modules.length, 1);
const [wat] = modules;
const snapshot = pinned(snapshotPath).toString().split("==== Core WebAssembly ====\n")[1]?.split("\n\n==== WIT ====")[0];
assert.ok(snapshot, "Expected the original core-module snapshot");
assert.equal(wat.trim(), snapshot.trim());
const lines = wat.trimEnd().split("\n");
const section = '  (@custom "component-type"';
const start = lines.indexOf(section);
assert.ok(start > 0 && start === lines.lastIndexOf(section));
assert.deepEqual(lines.slice(-2), ["  )", ")"]);
assert.ok(lines.slice(start + 1, -2).every((line) => !line.trim() || line.startsWith("    ")),
  "Expected the component metadata to be the last top-level member of the pinned printed module");
await Promise.all([
  Bun.write(join(generated, "checked.json"), JSON.stringify(artifact)),
  Bun.write(join(generated, "native.wat"), wat),
  Bun.write(join(generated, "native-core.wat"), `${lines.slice(0, start).join("\n")}\n)\n`),
]);

for (const { id, option: { Variant: left }, result: { Variant: right } } of cases) {
  const optionTerm = `{ Variant = { index = ${left.index}, fields = ${JSON.stringify(left.fields)} } }`;
  const resultTerm = `{ Variant = { index = ${right.index}, fields = ${JSON.stringify(right.fields)} } }`;
  await Bun.write(join(caseDirectory, `${id}.toml`), `[provenance]
found_by = "${sourcePath}"
reason = "Runtime probe of the original Option and Result fixture using the ${id} input."

[inputs]
PGM = { "$data-file" = "../checked.json" }
ENTRY = "${entry}"
ACTIONS = [{ CallExport = { name = "${target}", arguments = [
  { Record = { fields = [${optionTerm}] } },
  ${resultTerm},
] } }]

[expect]
halt = "stuck"
class = "finished"
compare = ["outcome", "guest_outcome"]

[expect.cells]
outcome = "completed"
guest_outcome = { Returned = { ty = "Unit", value = "Unit", resources = {} } }
`);
}
