import assert from "node:assert/strict";
import { join } from "node:path";
import { entry, fixtureInputs, packageDirectory, testName, variants, type Variant } from "./fixture";

const variant = Bun.argv[2] as Variant;
assert.ok(Object.hasOwn(variants, variant), "Expected a known fixture");
const { protocol, inputs } = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
assert.equal(inputs.entry, entry);
const target = { module: entry, index: 0 };
assert.deepEqual(inputs.invocations, [{ RunTest: target }]);
const executable = Bun.env.STARSTREAM_NAMESPACE_UTXO_ORACLE ?? join(packageDirectory,
  "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-token-output-oracle");
const result = Bun.spawnSync([executable, "--embedded-test"], { stdin: Buffer.from(JSON.stringify({
  protocol, inputs: { ...await fixtureInputs(variant), test_name: testName, scalar_events: true },
})), env: { ...Bun.env, RUST_BACKTRACE: "0" }, stdout: "pipe", stderr: "pipe" });

if (variant === "two-owners") {
  const failure = result.stderr.toString();
  assert.equal(result.exitCode, 101, failure);
  const panic = failure.match(/panicked at .*[/]starstream-to-wasm[/]src[/](component_encoder\.rs:[0-9]+:[0-9]+):\r?\n([^\r\n]+)/);
  assert.ok(panic, failure);
  assert.equal(panic[1], "component_encoder.rs:300:9");
  assert.equal(panic[2], "assertion failed: self.imported_interfaces.insert(name.to_owned())");
  console.log(JSON.stringify({ end: "rejected",
    message: `native component code generation panicked at ${panic[1]}: ${panic[2]}`, readings: [] }));
} else {
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const native = JSON.parse(result.stdout.toString());
  assert.equal(native.end, "final");
  assert.equal(native.cells.outcome, "returned");
  assert.ok(Array.isArray(native.cells.scalar_events));
  const application_events = native.cells.scalar_events.map(({ abi, name, values }: {
    abi: string; name: string; values: unknown[];
  }) => {
    assert.equal(abi, "observations");
    assert.equal(name, "value");
    return { Emit: { process: { Coordinator: { id: 0, declaration: { EmbeddedTest: target } } },
      declaration: { AbiEvent: { module: entry, abi: "Observations", name: "Value" } }, values } };
  });
  console.log(JSON.stringify({
    end: native.end, cells: { outcome: "completed", reason: "", guest: { trace: { application_events } } },
    readings: native.readings ?? [],
  }));
}
