import assert from "node:assert/strict";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { baseOracle, blob, harnessPath, name, nativeTarget, pin, repository, selectorPath } from "./fixture";

async function run(command: string[], cwd: string) {
  const child = Bun.spawn(command, { cwd, stdout: "inherit", stderr: "inherit" });
  assert.equal(await child.exited, 0, `${command[0]} failed building the pinned effect observer`);
}

const scratch = await mkdtemp(join(tmpdir(), "starstream-same-instance-effect-native-"));
try {
  const archive = Bun.env.STARSTREAM_PINNED_REPO;
  const pinned = archive ? resolve(archive) : join(scratch, "starstream");
  if (!archive) {
    await mkdir(pinned);
    const tar = join(scratch, "source.tar");
    await run(["git", "archive", "--format=tar", "--output", tar, pin], repository);
    await run(["tar", "-xf", tar], pinned);
  }
  for (const file of [selectorPath, harnessPath, "starstream-runtime/src/lib.rs", "starstream-interleaving-spec/src/trace.rs"]) {
    assert.deepEqual(Buffer.from(await Bun.file(join(pinned, file)).bytes()), blob(file), `Pinned archive differs for ${file}`);
  }

  const manifest = (await Bun.file(join(baseOracle, "Cargo.toml")).text())
    .replace('name = "starstream-ledger-handoff-oracle"', `name = "${name}"`)
    .replace(/path = "(?:\.\.\/)+([^"]+)"/g, (_entry, crate) => `path = ${JSON.stringify(join(pinned, crate))}`);
  const lock = (await Bun.file(join(baseOracle, "Cargo.lock")).text())
    .replace('name = "starstream-ledger-handoff-oracle"', `name = "${name}"`);
  const main = (await Bun.file(join(import.meta.dir, "native.rs")).text())
    .replace(`"/PINNED/${harnessPath}"`, JSON.stringify(join(pinned, harnessPath)));
  await mkdir(join(scratch, "src"));
  await Promise.all([
    Bun.write(join(scratch, "Cargo.toml"), manifest),
    Bun.write(join(scratch, "Cargo.lock"), lock),
    Bun.write(join(scratch, "rust-toolchain.toml"), blob("rust-toolchain.toml")),
    Bun.write(join(scratch, "src/main.rs"), main),
  ]);
  await run(["cargo", "build", "--offline", "--locked", "--jobs", "2", "--target-dir", nativeTarget], scratch);
} finally {
  await rm(scratch, { recursive: true, force: true });
}
