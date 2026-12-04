import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { join } from "node:path";
import { parseSource } from "../../../../../../syntax/run";

const fixtures = {
  "imports": "a3d3dbd0b1e5ffa918ae2d7ec21bb721dcc78fb61a225c3100ab42f59e2b3da8",
  "declaration-registration": "0a449b2edec701102fa4073ee66b5bef299801e6b4040a10a10eff8557daa1cd",
  "return-type": "d53717a871c47794a136f6ecb42cb0cd8fef586ab4e92364a745345ed40e6bb8",
};
const generated = join(import.meta.dir, "generated");
await mkdir(generated, { recursive: true });
for (const [name, hash] of Object.entries(fixtures)) {
  const path = join(import.meta.dir, "fixtures", name + ".star");
  assert.equal(Bun.CryptoHasher.hash("sha256", await Bun.file(path).bytes(), "hex"), hash);
  await Bun.write(join(generated, name + ".json"), JSON.stringify(parseSource(path)) + "\n");
  await Bun.write(join(generated, name + ".toml"), `[inputs]\nPGM = { "$data-file" = "${name}.json" }\nHELPER = "choose"\n`);
}
