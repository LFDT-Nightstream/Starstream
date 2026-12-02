import assert from "node:assert/strict";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { ledgerOracle, nativeName, nativeTarget, pin, pinnedBlob, repository, sourcePath } from "./fixture";

async function run(command: string[], cwd: string) {
  const child = Bun.spawn(command, { cwd, stdout: "inherit", stderr: "inherit" });
  assert.equal(await child.exited, 0, `${command[0]} failed for the pinned UTXO finalization observer`);
}

const scratch = await mkdtemp(join(tmpdir(), "starstream-multi-utxo-native-"));
try {
  const archive = Bun.env.STARSTREAM_PINNED_REPO;
  const pinned = archive ? resolve(archive) : join(scratch, "starstream");
  if (!archive) {
    await mkdir(pinned);
    const tar = join(scratch, "source.tar");
    await run(["git", "archive", "--format=tar", "--output", tar, pin], repository);
    await run(["tar", "-xf", tar], pinned);
  }

  for (const file of [
    sourcePath, "starstream-proving-runtime/tests/runtime_e2e.rs",
    "starstream-interleaving-spec/src/trace.rs", "starstream-interleaving-spec/src/interleaver.rs",
    "starstream-proving-runtime/src/templates.rs", "starstream-to-wasm/src/lib.rs",
  ]) assert.deepEqual(Buffer.from(await Bun.file(join(pinned, file)).bytes()), pinnedBlob(file), `Pinned archive differs for ${file}`);

  const manifest = (await Bun.file(join(ledgerOracle, "Cargo.toml")).text())
    .replace('name = "starstream-ledger-handoff-oracle"', `name = "${nativeName}"`)
    .replace(/path = "(?:\.\.\/)+([^"]+)"/g, (_entry, crate) => `path = ${JSON.stringify(join(pinned, crate))}`);
  const lock = (await Bun.file(join(ledgerOracle, "Cargo.lock")).text())
    .replace('name = "starstream-ledger-handoff-oracle"', `name = "${nativeName}"`);
  const harness = join(pinned, sourcePath);
  const main = (await Bun.file(join(import.meta.dir, "native.rs")).text())
    .replace('"/PINNED/starstream-proving-runtime/tests/common/mod.rs"', JSON.stringify(harness));
  await Bun.write(join(scratch, "Cargo.toml"), manifest);
  await Bun.write(join(scratch, "Cargo.lock"), lock);
  await Bun.write(join(scratch, "rust-toolchain.toml"), pinnedBlob("rust-toolchain.toml"));
  await mkdir(join(scratch, "src"));
  await Bun.write(join(scratch, "src/main.rs"), main);
  await run(["cargo", "build", "--offline", "--locked", "--jobs", "2", "--target-dir", nativeTarget], scratch);
  console.log(join(nativeTarget, "debug", nativeName));
} finally {
  await rm(scratch, { recursive: true, force: true });
}
