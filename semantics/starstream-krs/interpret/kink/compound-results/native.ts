import assert from "node:assert/strict";
import { join } from "node:path";
import { fixtures, packageDirectory, sourcePath } from "./fixture";

const { protocol, inputs } = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
const fixture = fixtures.find(({ entry }) => entry === inputs.entry);
assert.ok(fixture, "Expected an authored compound-result fixture");
assert.equal(inputs.invocations.length, 1);
const { CallExport } = inputs.invocations[0];
assert.equal(CallExport.name, fixture.name);
assert.deepEqual(CallExport.arguments, [fixture.cases[0].argument]);

const source = { $hex: (await Bun.file(sourcePath(fixture.entry)).bytes()).toHex() };
const oracle = Bun.env.STARSTREAM_COMPOUND_RESULT_ORACLE ?? join(packageDirectory,
  "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-checked-u64-oracle");
const run = Bun.spawnSync([oracle, "--checked-integer"], {
  stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
    source, width: "i64",
    // The reference reaches code generation before examining the integer call.
    target: { name: fixture.name, arguments: [] },
  } })),
  env: { ...Bun.env, RUST_BACKTRACE: "1" },
  stdout: "pipe",
  stderr: "pipe",
});
const stderr = run.stderr.toString();
assert.equal(run.exitCode, 101, stderr || run.stdout.toString());
const panic = stderr.match(/panicked at .*[/]starstream-to-wasm[/]src[/](component_abi\.rs:[0-9]+:[0-9]+):\r?\n([^\r\n]+)/);
assert.ok(panic, stderr);
assert.equal(panic[1], `component_abi.rs:${fixture.nativeLine}:48`);
assert.equal(panic[2], "not yet implemented");
assert.match(stderr, /ComponentAbiType>::get_store_fns/);
assert.match(stderr, /Compiler>::make_component_export_wrapper_fn/);
console.log(JSON.stringify({
  end: "rejected",
  message: `native code generation panicked at ${panic[1]}: ${panic[2]}`,
  readings: [],
}));
