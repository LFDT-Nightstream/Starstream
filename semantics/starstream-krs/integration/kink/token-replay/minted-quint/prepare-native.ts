import assert from "node:assert/strict";
import { symlink } from "node:fs/promises";
import { join, resolve } from "node:path";

const [archivePath, outputPath] = Bun.argv.slice(2);
assert.ok(archivePath && outputPath, "Usage: bun prepare-native.ts <pinned archive> <scratch output>");
const archive = resolve(archivePath);
const output = resolve(outputPath);
const prepared = Bun.spawnSync(["bun", join(import.meta.dir, "../../loaded-token-transfer/traced/prepare-native.ts"),
  archive, output], { stdout: "inherit", stderr: "inherit" });
assert.equal(prepared.exitCode, 0);
const base = "starstream-pinned-attached-detach-replay-probe";
const executable = "starstream-pinned-minted-execution-oracle";
for (const name of ["Cargo.toml", "Cargo.lock"]) {
  const file = join(output, name);
  const source = await Bun.file(file).text();
  assert.ok(source.includes(`name = "${base}"`));
  await Bun.write(file, source.replace(`name = "${base}"`, `name = "${executable}"`));
}
await Bun.write(join(output, "src/main.rs"), Bun.file(join(import.meta.dir, "native.rs")));
await symlink(archive, join(output, "src/archive"), "dir");
