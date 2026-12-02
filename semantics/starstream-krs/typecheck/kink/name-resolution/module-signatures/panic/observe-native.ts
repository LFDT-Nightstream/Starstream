import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory } from "../../../../../krs-run";
import { nativeInputs } from "./prepare";

const { protocol, inputs } = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
type StringTerm = { $string: string };
const { Modules: { entries, modules } } = await Bun.file(join(import.meta.dir, "generated", "graph.json")).json() as {
  Modules: { entries: StringTerm[]; modules: { Module: { id: string; source: unknown; imports: { $map: [StringTerm, StringTerm][] } } }[] };
};
assert.deepEqual(inputs.graph, { Modules: {
  entries: entries.map((entry) => entry.$string),
  modules: modules.map(({ Module: { imports, ...module } }) => ({ Module: {
    ...module, imports: Object.fromEntries(imports.$map.map(([path, target]) => [path.$string, target.$string])),
  } })),
} });
const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const result = Bun.spawnSync([oracle, "--disclosure-warning-diagnostics"], {
  stdin: Buffer.from(JSON.stringify({ protocol, inputs: await nativeInputs() })),
});
const stderr = result.stderr.toString();
assert.equal(result.exitCode, 101, stderr);
const panic = /(starstream-compiler\/src\/typecheck\/infer\.rs:733:\d+):\n(No errors, but typed definition was unused:[\s\S]*?)\n(?:note:|$)/.exec(stderr);
assert.ok(panic, stderr);
assert.match(panic[2], /name: "Kept"/);
const retainedDefinition = panic[2].replace(/^( +)\d+: Struct\(/m, "$1<address>: Struct(").trimEnd();
console.log(JSON.stringify({
  end: "rejected",
  refused: { end: "crate::module_graph::reject", reason: "unused-typed-definition" },
  message: `${panic[1]}\n${retainedDefinition}`,
  readings: [],
}));
