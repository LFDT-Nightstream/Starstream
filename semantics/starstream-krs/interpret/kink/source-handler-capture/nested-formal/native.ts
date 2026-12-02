import assert from "node:assert/strict";
import { join } from "node:path";
import { capture, control, packageDirectory, source, target, testName } from "./fixture";

const { protocol, inputs } = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
const mode = Bun.argv[2];
assert.ok(mode === "codegen" || mode === "runtime");
const entry = mode === "codegen" ? capture : control;
assert.equal(inputs.entry, entry);
assert.deepEqual(inputs.invocations, [{ RunTest: target(entry) }]);
const nativeTarget = join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug");
const executable = mode === "codegen"
  ? Bun.env.STARSTREAM_HANDLER_CODEGEN_ORACLE ?? join(nativeTarget, "starstream-pinned-checked-u64-oracle")
  : Bun.env.STARSTREAM_HANDLER_RUNTIME_ORACLE ?? join(nativeTarget, "starstream-pinned-token-output-oracle");
const encoded = { $hex: (await source(entry)).toHex() };
const result = Bun.spawnSync([executable, mode === "codegen" ? "--checked-integer" : "--embedded-test"], {
  stdin: Buffer.from(JSON.stringify({ protocol, inputs: mode === "codegen"
    ? { source: encoded, width: "i64", target: { name: "run", arguments: [] } }
    : { source: encoded, entry_path: entry, test_name: testName, scalar_events: true } })),
  stdout: "pipe", stderr: "pipe",
});

if (mode === "codegen") {
  assert.notEqual(result.exitCode, 0);
  const failure = result.stderr.toString().trim();
  const prefix = "Error: native overflow fixture compile: ";
  assert.ok(failure.startsWith(prefix), failure);
  const message = failure.slice(prefix.length);
  assert.match(message, /unknown name input".*span: 326\.\.331/);
  console.log(JSON.stringify({ end: "rejected", message, readings: [] }));
} else {
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const reference = JSON.parse(result.stdout.toString());
  assert.equal(reference.end, "final");
  assert.equal(reference.cells.outcome, "returned");
  const application_events = reference.cells.scalar_events.map(({ abi, name, values }: {
    abi: string; name: string; values: unknown[];
  }) => {
    assert.equal(abi, "effects");
    assert.equal(name, "log");
    return { Emit: {
      process: { Coordinator: { id: 0, declaration: { EmbeddedTest: target(entry) } } },
      declaration: { AbiEvent: { module: entry, abi: "Effects", name: "Log" } },
      values,
    } };
  });
  console.log(JSON.stringify({
    end: "final", cells: { outcome: "completed", reason: "", guest: { trace: { application_events } } }, readings: [],
  }));
}
