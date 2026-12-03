import assert from "node:assert/strict";
import { dirname } from "node:path";
import { canonicalJSON } from "../../../typecheck/diagnostics-kink/wasm-upstream/checked-signatures/signatures";
import { classifyCheckedScripts, type ScriptSignature } from "./classification";
import { exportsByInput, nativeOracle, sourcePath, verifySource } from "./fixture";

const request = await Bun.stdin.json() as { protocol: string; inputs: { entry_path: string; source: { $hex: string } } };
assert.equal(request.protocol, "kink-implementation/6");
const id = request.inputs.entry_path.replace(/\.star$/, "") as keyof typeof exportsByInput;
assert.ok(Object.hasOwn(exportsByInput, id));
const entry = sourcePath(id);
const source = Buffer.from(request.inputs.source.$hex, "hex");
assert.deepEqual(source, Buffer.from(await Bun.file(entry).bytes()));
await verifySource(id, source);

let exported: ScriptSignature[];
if (Bun.argv[2] === "native") {
  const child = Bun.spawnSync([nativeOracle, ...exportsByInput[id]], { stdin: source });
  assert.equal(child.exitCode, 0, child.stderr.toString());
  exported = JSON.parse(child.stdout.toString()) as ScriptSignature[];
} else {
  assert.equal(Bun.argv[2], "checked");
  const [{checkGraph}, {loadModuleGraph}] = await Promise.all([
    import("../../../typecheck/run"), import("../../../syntax/module-graph"),
  ]);
  const end = checkGraph(loadModuleGraph(entry, dirname(entry)));
  exported = classifyCheckedScripts(end as Parameters<typeof classifyCheckedScripts>[0]);
}

exported.sort((a, b) => a.name.localeCompare(b.name));
assert.deepEqual(exported.map(({name}) => name), [...exportsByInput[id]].sort());
console.log(JSON.stringify({ end: "final", cells: { diagnostic: canonicalJSON(exported) }, readings: [] }));
