import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { parseSource } from "../../../../../syntax/run";

const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
for (const { source, prefix, sha256 } of [
  { source: "observed-formals.star", prefix: "", sha256: "83c62138c826edc93bf6c4858b27794f3610069f75e1b69b927e61d41906e810" },
  { source: "nested-member-formals.star", prefix: "nested-", sha256: "2c5a07f04e1e3c6f6a8a9fbd10c66ce7e4673bf94d8f53d5992d39978f7d4729" },
]) {
  const path = join(import.meta.dir, source);
  assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(path).bytes(), "hex"), sha256);
  const data = prefix + "source.json";
  await Bun.write(join(generated, data), JSON.stringify(parseSource(path)) + "\n");
  for (const side of ["left", "right"]) {
    await Bun.write(join(generated, prefix + side + ".toml"), [
      "[inputs]",
      'PGM = { "$data-file" = "' + data + '" }',
      `ROUTINE = "read_${side}"`,
      'FORMAL = "input"',
      "",
    ].join("\n"));
  }
}
