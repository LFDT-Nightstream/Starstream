import assert from "node:assert/strict";
import { join } from "node:path";
import { fixtures, packageDirectory, sourcePath, testName } from "./fixture";

const { protocol, inputs } = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
const { entry, invocations } = inputs;
assert.ok(Object.hasOwn(fixtures, entry), "Unknown handler binding fixture");
const fixture = fixtures[entry as keyof typeof fixtures];
const mode = Bun.argv[2];
assert.equal(mode, fixture.native);
const target = { module: entry, index: 0 };
assert.deepEqual(invocations, [{ RunTest: target }]);
const source = { $hex: (await Bun.file(sourcePath(entry)).bytes()).toHex() };
const nativeTarget = join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle/target/debug");
const executable = mode === "runtime"
  ? Bun.env.STARSTREAM_HANDLER_RUNTIME_ORACLE ?? join(nativeTarget, "starstream-pinned-token-output-oracle")
  : Bun.env.STARSTREAM_HANDLER_CODEGEN_ORACLE ?? join(nativeTarget, "starstream-pinned-checked-u64-oracle");
const result = Bun.spawnSync([executable, mode === "runtime" ? "--embedded-test" : "--checked-integer"], {
  stdin: Buffer.from(JSON.stringify({ protocol, inputs: mode === "runtime"
    ? { source, entry_path: entry, test_name: testName, scalar_events: true }
    : { source, width: "i64", target: { name: "run", arguments: [] } },
  })),
  stdout: "pipe",
  stderr: "pipe",
});

if (mode === "codegen") {
  assert.notEqual(result.exitCode, 0);
  const failure = result.stderr.toString().trim();
  const prefix = "Error: native overflow fixture compile: ";
  assert.ok(failure.startsWith(prefix), failure);
  console.log(JSON.stringify({ end: "rejected", message: failure.slice(prefix.length), readings: [] }));
} else {
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const reference = JSON.parse(result.stdout.toString());
  assert.equal(reference.end, "final");
  assert.equal(reference.cells.outcome, "returned");
  assert.ok(Array.isArray(reference.cells.scalar_events));
  const application_events = reference.cells.scalar_events.map(({ abi, name, values }: {
    abi: string; name: string; values: unknown[];
  }) => {
    assert.equal(abi, "effects");
    assert.equal(name, "log");
    return { Emit: {
      process: { Coordinator: { id: 0, declaration: { EmbeddedTest: target } } },
      declaration: { AbiEvent: { module: entry, abi: "Effects", name: "Log" } },
      values,
    } };
  });
  console.log(JSON.stringify({
    end: reference.end,
    cells: { outcome: "completed", reason: "", guest: { trace: { application_events } } },
    readings: reference.readings ?? [],
  }));
}
