import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";

const { protocol, inputs } = await Bun.stdin.json();
assert.equal(protocol, "kink-implementation/6");
const entry = "handler-outer-read.star";
assert.equal(inputs.entry, entry);
assert.deepEqual(inputs.invocations, [{ RunTest: { module: entry, index: 0 } }]);
const bytes = await Bun.file(join(import.meta.dir, "fixtures", entry)).bytes();
assert.equal(new Bun.CryptoHasher("sha256").update(bytes).digest("hex"),
  "ede1c7f4f28dd1eb38144da6679c369a5dc38ac535e4767ae6926d21934095d4");
const executable = Bun.env.STARSTREAM_HANDLER_CODEGEN_ORACLE ?? join(packageDirectory,
  "integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-checked-u64-oracle");
const result = Bun.spawnSync([executable, "--checked-integer"], {
  stdin: Buffer.from(JSON.stringify({ protocol, inputs: {
    source: { $hex: bytes.toHex() }, width: "i64", target: { name: "run", arguments: [] },
  } })),
});
const failure = result.stderr.toString().trim();
const prefix = "Error: native overflow fixture compile: ";
assert.notEqual(result.exitCode, 0, "Expected pinned native lowering to reject the enclosing read");
assert.ok(failure.startsWith(prefix), failure);
const message = failure.slice(prefix.length);
assert.match(message, /unknown name value/);
console.log(JSON.stringify({ end: "rejected", message, readings: [] }));
