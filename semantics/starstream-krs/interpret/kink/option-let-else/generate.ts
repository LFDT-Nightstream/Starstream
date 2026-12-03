import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join, resolve } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { loadModuleGraph } from "../../../syntax/module-graph";
import { elaborateGraph } from "../../../typecheck/run";
import { cases, entry, pin, snapshotPath, sourcePath, target } from "./fixture";

const repository = resolve(packageDirectory, "../..");

function pinned(path: string) {
  const capture = Bun.spawnSync(["git", "show", `${pin}:${path}`], { cwd: repository });
  assert.equal(capture.exitCode, 0, capture.stderr.toString());
  return capture.stdout;
}

const generated = join(import.meta.dir, "generated");
const caseDirectory = join(generated, "cases");
await mkdir(caseDirectory, { recursive: true });
const source = pinned(sourcePath);
const sourceFile = join(generated, entry);
await Bun.write(sourceFile, source);
type Script = { name: string; result: unknown; parameters: unknown[]; body: unknown };
type CheckedModule = { id: string; program: { Definitions: { definitions: { Script: Script }[] } } };
type CheckedGraph = { Modules: { entries: string[]; modules: { Module: CheckedModule }[] } };
const artifact = elaborateGraph(loadModuleGraph(sourceFile)) as CheckedGraph;
assert.equal(artifact.Modules.modules.length, 1);
const { Module } = artifact.Modules.modules[0];
assert.deepEqual(artifact.Modules.entries, [entry]);
assert.equal(Module.id, entry);
assert.equal(Module.program.Definitions.definitions.length, 1);
const [{ Script }] = Module.program.Definitions.definitions;
assert.equal(Script.name, target);
assert.equal(Script.result, "I64");
const option = { Enum: { representation: "Option", variants: [
  { Case: { name: "None", payload: "Unit" } },
  { Case: { name: "Some", payload: { Tuple: { members: { More: { head: "I64", rest: "End" } } } } } },
] } };
assert.deepEqual(Script.parameters, [{ Value: { name: "value", slot: 0, ty: option } }]);
assert.deepEqual(Script.body, { MatchVariants: {
  subject: { ValueArgument: { slot: 0, ty: option } },
  arms: [
    { Case: { index: 1, bindings: [{ Field: { index: 0, slot: 0, ty: "I64" } }],
      body: { Tail: { value: { Local: { slot: 0, ty: "I64" } } } } } },
    { Default: {
      body: { Return: { value: { Integer: { ty: "I64", value: 0 } } } } } },
  ],
} });

const request = { protocol: "kink-implementation/6", inputs: {
  entry_path: entry, source: { $hex: source.toString("hex") }, fixture_paths: [], fixture_sources: [], workspace: false,
} };
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const compiled = Bun.spawnSync([oracle, "--core-wasm"], { stdin: Buffer.from(JSON.stringify(request)) });
assert.equal(compiled.exitCode, 0, compiled.stderr.toString());
const reply = JSON.parse(compiled.stdout.toString());
assert.equal(reply.end, "final");
const printed = Object.values(reply.cells.wat) as string[];
assert.equal(printed.length, 1);
const snapshot = pinned(snapshotPath).toString().split("==== Core WebAssembly ====\n")[1]?.split("\n\n==== WIT ====")[0];
assert.ok(snapshot, "Expected the original core-module snapshot");
assert.equal(printed[0].trim(), snapshot.trim());
const lines = printed[0].trimEnd().split("\n");
const metadata = '  (@custom "component-type"';
const metadataStart = lines.indexOf(metadata);
assert.ok(metadataStart > 0 && metadataStart === lines.lastIndexOf(metadata), "Expected one component-type section");
assert.deepEqual(lines.slice(-2), ["  )", ")"]);
assert.ok(lines.slice(metadataStart + 1, -2).every((line) => !line.trim() || line.startsWith("    ")),
  "The component metadata must be the last top-level member of the pinned printed module");
await Promise.all([
  Bun.write(join(generated, "checked.json"), JSON.stringify(artifact)),
  Bun.write(join(generated, "native.wat"), printed[0]),
  // The core-only CLI consumes the executable module independently of its component metadata.
  Bun.write(join(generated, "native-core.wat"), `${lines.slice(0, metadataStart).join("\n")}\n)\n`),
]);
for (const { id, argument: { Variant: { index, fields } }, returned } of cases) {
  await Bun.write(join(caseDirectory, `${id}.toml`), `[provenance]
found_by = "${sourcePath}"
reason = "Runtime probe of the original Option let-else snapshot fixture using the ${id} input."

[inputs]
PGM = { "$data-file" = "../checked.json" }
ENTRY = "${entry}"
ACTIONS = [{ CallExport = { name = "${target}", arguments = [{ Variant = { index = ${index}, fields = ${JSON.stringify(fields)} } }] } }]

[expect]
halt = "stuck"
class = "finished"
compare = ["outcome", "guest_outcome"]

[expect.cells]
outcome = "completed"
guest_outcome = { Returned = { ty = "I64", value = ${returned}, resources = {} } }
`);
}
