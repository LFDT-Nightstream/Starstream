import assert from "node:assert/strict";
import { join } from "node:path";

const leaf = import.meta.dir;
const receipt = await Bun.file(join(leaf, "NATIVE-RECEIPT.json")).json() as {
  programs: { id: string; source: string; sha256: string; codes: string[] }[];
};
const verified = [];
for (const program of receipt.programs) {
  const bytes = await Bun.file(join(leaf, program.source)).arrayBuffer();
  assert.equal(new Bun.CryptoHasher("sha256").update(bytes).digest("hex"), program.sha256);
  const entry_path = program.id + ".star";
  const input = JSON.stringify({ protocol: "kink-implementation/6", inputs: {
    source: { $hex: Buffer.from(bytes).toString("hex") }, entry_path,
  } });
  const result = Bun.spawnSync(["bun", "observe.ts", "--native"], { cwd: leaf, stdin: Buffer.from(input) });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  const outcome = JSON.parse(result.stdout.toString());
  assert.equal(outcome.end, "final");
  assert.deepEqual(JSON.parse(outcome.cells.diagnostic), program.codes.map(code => [entry_path, code, "error"]));
  verified.push(program.id);
}
console.log(JSON.stringify({ mode: "module-check", verified }));
