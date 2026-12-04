import assert from "node:assert/strict";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { nativeBase, nativeName, nativeTarget, pin, repository } from "./fixture";

const harness = "starstream-runtime/tests/common/mod.rs";
const baseName = "starstream-ledger-handoff-oracle";
function gitSource(path: string) {
  const result = Bun.spawnSync(["git", "show", `${pin}:${path}`], { cwd: repository, stdout: "pipe", stderr: "pipe" });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return result.stdout;
}
async function run(command: string[], cwd: string) {
  const child = Bun.spawn(command, { cwd, stdout: "inherit", stderr: "inherit" });
  assert.equal(await child.exited, 0, command.join(" "));
}

const scratch = await mkdtemp(join(tmpdir(), "starstream-persisted-callback-native-"));
try {
  const archive = Bun.env.STARSTREAM_PINNED_REPO;
  const pinned = archive ? resolve(archive) : join(scratch, "starstream");
  if (!archive) {
    await mkdir(pinned);
    const tar = join(scratch, "source.tar");
    await run(["git", "archive", "--output", tar, pin], repository);
    await run(["tar", "-xf", tar, "-C", pinned], scratch);
  }
  const crates = ["starstream-compiler", "starstream-runtime", "starstream-to-wasm"];
  const workspaceMembers = /^members = \[.*?^\]\n/ms;
  const manifestWithoutMembers = (content: string) => content.replace(workspaceMembers, "");
  const archivedManifest = await Bun.file(join(pinned, "Cargo.toml")).text();
  assert.equal(manifestWithoutMembers(archivedManifest), manifestWithoutMembers(gitSource("Cargo.toml").toString()));
  for (const file of [harness, ...crates.flatMap(crate => [join(crate, "Cargo.toml"), join(crate, "src/lib.rs")])]) {
    const archived = Buffer.from(await Bun.file(join(pinned, file)).bytes());
    assert.ok(archived.equals(gitSource(file)), `Pinned archive differs for ${file}`);
  }
  const manifest = (await Bun.file(join(nativeBase, "Cargo.toml")).text())
    .replace(`name = "${baseName}"`, `name = "${nativeName}"`)
    .replace("[dependencies]", '[dependencies]\ntracing = "0.1"')
    .replace(/path = "(?:\.\.\/)+([^"]+)"/g, (_, crate) => `path = ${JSON.stringify(join(pinned, crate))}`);
  const lock = (await Bun.file(join(nativeBase, "Cargo.lock")).text()).replace(
    new RegExp(`(name = "${baseName}"\\n[\\s\\S]*? "tokio",\\n)`),
    entry => entry.replace(baseName, nativeName) + ' "tracing",\n',
  );
  assert.ok(lock.includes(`name = "${nativeName}"`));
  const main = (await Bun.file(join(import.meta.dir, "native.rs")).text())
    .replace(`"/PINNED/${harness}"`, JSON.stringify(join(pinned, harness)));
  await mkdir(join(scratch, "src"));
  await Promise.all([
    Bun.write(join(scratch, "Cargo.toml"), manifest),
    Bun.write(join(scratch, "Cargo.lock"), lock),
    Bun.write(join(scratch, "rust-toolchain.toml"), gitSource("rust-toolchain.toml")),
    Bun.write(join(scratch, "src/main.rs"), main),
  ]);
  await run(["cargo", "build", "--offline", "--locked", "--jobs", "2", "--target-dir", nativeTarget], scratch);
} finally {
  await rm(scratch, { recursive: true, force: true });
}
