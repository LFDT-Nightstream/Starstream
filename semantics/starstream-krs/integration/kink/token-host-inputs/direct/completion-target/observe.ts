import assert from "node:assert/strict";
import { join } from "node:path";
import { pin, provenance, repository } from "./provenance";


const fixture = "starstream-to-wasm/tests/inputs/token_attach.star";
const request = await Bun.stdin.text();
const { protocol, inputs } = JSON.parse(request) as {
  protocol: string;
  inputs: { entry_path: string; source: { $hex: string }; script_name: string };
};
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry_path, "token_attach.star");
assert.ok(["move_token", "attach_any"].includes(inputs.script_name));
const original = Bun.spawnSync(["git", "-C", repository, "show", `${pin}:${fixture}`]);
assert.equal(original.exitCode, 0, original.stderr.toString());
assert.deepEqual(Buffer.from(inputs.source.$hex, "hex"), original.stdout, fixture);

const env = { ...Bun.env };
if (Bun.argv[2] === "--native") {
  const executable = Bun.env.STARSTREAM_COMPLETION_TOKEN_INPUT_ORACLE;
  assert.ok(executable, "Set STARSTREAM_COMPLETION_TOKEN_INPUT_ORACLE to the attested token dispatch observer");
  assert.deepEqual(await Bun.file(executable + ".provenance.json").json(), await provenance(executable),
    "Token observer must come from the completion-target build");
  env.STARSTREAM_NATIVE_ORACLE = executable;
}
const child = Bun.spawn([process.execPath, join(import.meta.dir, "../observe.ts"), ...Bun.argv.slice(2)], {
  env, stdin: Buffer.from(request), stdout: "inherit", stderr: "inherit",
});
process.exitCode = await child.exited;
