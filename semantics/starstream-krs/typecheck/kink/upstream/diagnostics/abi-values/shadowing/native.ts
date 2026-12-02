import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory } from "../../../../../../krs-run";
import { nativeDiagnosticCategory } from "../../../../native-diagnostic";
import { fixture } from "./fixtures";

const { protocol, inputs } = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
const [name, ...rest] = inputs.graph.Modules.entries as (string | { $string: string })[];
assert.equal(rest.length, 0);
const entry = typeof name === "string" ? name : name.$string;
assert.ok(entry.endsWith(".star"));
const { path, reportNativeDefect } = fixture(entry.slice(0, -".star".length));
const executable = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
const source = await Bun.file(path).bytes();
const observation = Bun.spawnSync([executable, "--graph-check"], { stdin: Buffer.from(JSON.stringify({
  protocol,
  inputs: { entry_path: entry, source: { $hex: Buffer.from(source).toString("hex") } },
})) });
assert.equal(observation.exitCode, 0, observation.stderr.toString());
const native = JSON.parse(observation.stdout.toString());
if (native.end === "final") {
  console.log(JSON.stringify(native));
} else {
  const reason = nativeDiagnosticCategory(native, { E0049: "linear-abi-method-use" });
  console.log(JSON.stringify({
    end: "rejected", refused: { end: "crate::module_graph::reject", reason }, readings: [],
    ...(reportNativeDefect ? { message: native.message } : {}),
  }));
}
