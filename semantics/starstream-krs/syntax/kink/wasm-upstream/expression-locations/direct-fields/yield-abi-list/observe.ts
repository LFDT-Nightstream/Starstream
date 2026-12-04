import assert from "node:assert/strict";
import { join } from "node:path";
import { nativeFields, sourceOrder } from "../observe";
import { observeTypedFields } from "../typed-fields";

const { protocol, inputs } = await Bun.stdin.json() as {
  protocol: string; inputs: { entry_path: string; source: { $hex: string }; needs_sha256lib?: boolean };
};
assert.equal(protocol, "kink-implementation/6");
const mode = Bun.argv[2];
assert.ok(mode === "native" || mode === "krs");
const bytes = Buffer.from(inputs.source.$hex, "hex");
assert.equal(inputs.entry_path, "trailing-comma.star");
const expected = await Bun.file(join(import.meta.dir, "fixtures", inputs.entry_path)).bytes();
assert.deepEqual(bytes, Buffer.from(expected));
assert.ok(!inputs.needs_sha256lib);
const fields = mode === "native"
  ? await nativeFields(bytes, false)
  : await observeTypedFields(bytes, inputs.entry_path);
const abiNames = sourceOrder(fields.filter(({ kind }) => kind === "yield-abi"));
console.log(JSON.stringify({ end: "final", cells: { diagnostic: JSON.stringify(abiNames) }, readings: [] }));
