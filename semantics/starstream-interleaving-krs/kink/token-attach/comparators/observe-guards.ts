import assert from "node:assert/strict";
import { join } from "node:path";

const hash = (bytes: Uint8Array) => Bun.CryptoHasher.hash("sha256", bytes, "hex");
const compDir = import.meta.dir;
const casesDir = join(compDir, "..", "cases");
const receipt = await Bun.file(join(compDir, "guard-observations.json")).json() as {
  source_sha256: string;
  observations: { id: string; input_sha256: string; result: unknown }[];
};
assert.equal(hash(await Bun.file(join(compDir, "guard-checkpoints.qnt")).bytes()), receipt.source_sha256);
const { protocol, inputs } = await Bun.stdin.json() as { protocol: string; inputs: { step?: unknown } };
assert.equal(protocol, "kink-implementation/6");
const observed = await Promise.all(receipt.observations.map(async row => {
  const input = await Bun.file(join(casesDir, row.id + ".json")).bytes();
  assert.equal(hash(input), row.input_sha256);
  return { ...row, program: JSON.parse(Buffer.from(input).toString()) };
}));
const matched = observed.find(row => Bun.deepEquals(row.program, inputs.step));
assert.ok(matched, "Expected a checkpoint from the frozen guard replay");
console.log(JSON.stringify({ end: "final", cells: { result: matched.result }, readings: [] }));
