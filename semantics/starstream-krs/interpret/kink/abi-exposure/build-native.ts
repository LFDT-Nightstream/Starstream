import assert from "node:assert/strict";
import { copyFile, mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { packageDirectory } from "../../../krs-run";

const revision = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const repository = resolve(packageDirectory, "../..");
const tool = "starstream-pinned-guest-abi-exposure-oracle";
const base = "starstream-ledger-handoff-oracle";
const oracle = join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle");
const sourceDirs = ["starstream-runtime", "starstream-compiler", "starstream-types", "starstream-to-wasm", "starstream-wasm-opt"];

async function run(command: string[], cwd: string) {
  const child = Bun.spawn(command, { cwd, stdout: "inherit", stderr: "inherit" });
  assert.equal(await child.exited, 0, `${command[0]} failed building the pinned ABI exposure oracle`);
}

function git(...args: string[]): Buffer {
  const output = Bun.spawnSync(["git", ...args], { cwd: repository });
  assert.equal(output.exitCode, 0, output.stderr.toString());
  return output.stdout;
}

async function checkArchive(pinned: string) {
  for (const row of git("ls-tree", "-rz", revision, "--", ...sourceDirs).toString().split("\0").filter(Boolean)) {
    const [entry, file] = row.split("\t");
    if (file.startsWith("starstream-to-wasm/tests/")) continue;
    const hash = entry.split(" ")[2];
    const bytes = await Bun.file(join(pinned, file)).bytes();
    const actual = new Bun.CryptoHasher("sha1").update("blob " + bytes.length + "\0").update(bytes).digest("hex");
    assert.equal(actual, hash, `Pinned oracle source differs for ${file}`);
  }
  const workspace = (bytes: Buffer) => {
    const manifest = Bun.TOML.parse(bytes.toString()) as { workspace: { members?: string[] } };
    delete manifest.workspace.members;
    return manifest;
  };
  const actual = Buffer.from(await Bun.file(join(pinned, "Cargo.toml")).bytes());
  assert.deepEqual(workspace(actual), workspace(git("show", `${revision}:Cargo.toml`)));
}

const scratch = await mkdtemp(join(tmpdir(), "starstream-guest-abi-native-"));
try {
  const pinned = Bun.env.STARSTREAM_PINNED_REPO ? resolve(Bun.env.STARSTREAM_PINNED_REPO) : join(scratch, "source");
  if (Bun.env.STARSTREAM_PINNED_REPO) {
    await checkArchive(pinned);
  } else {
    await mkdir(pinned);
    const archive = join(scratch, "source.tar");
    await run(["git", "archive", "--output", archive, revision], repository);
    await run(["tar", "-xf", archive, "-C", pinned], scratch);
  }

  // Reuse the pinned dependency resolution and Wasmtime build of the existing ledger oracle.
  const manifest = (await Bun.file(join(oracle, "Cargo.toml")).text())
    .replace(base, tool)
    .replace(/path = "(?:\.\.\/)+([^"]+)"/g, (_entry, crate) => `path = ${JSON.stringify(join(pinned, crate))}`);
  const lock = (await Bun.file(join(oracle, "Cargo.lock")).text())
    .replace(new RegExp(`name = "${base}"[\\s\\S]*?\\n "tokio",`),
      block => block.replace(base, tool) + '\n "tracing",')
    .replace(/\n\[\[patch\.unused\]\]\nname = "krs"\nversion = "0\.1\.0"\n$/, "");
  assert.ok(lock.includes(`name = "${tool}"`));
  await mkdir(join(scratch, "src"));
  await Promise.all([
    Bun.write(join(scratch, "Cargo.toml"), manifest + '\ntracing = "0.1"\n'),
    Bun.write(join(scratch, "Cargo.lock"), lock),
    Bun.write(join(scratch, "rust-toolchain.toml"), git("show", `${revision}:rust-toolchain.toml`)),
    copyFile(join(import.meta.dir, "native.rs"), join(scratch, "src/main.rs")),
    copyFile(join(pinned, "starstream-runtime/tests/common/mod.rs"), join(scratch, "src/runtime_common.rs")),
  ]);
  const target = resolve(Bun.env.CARGO_TARGET_DIR ?? join(oracle, "target"));
  await run(["cargo", "build", "--offline", "--locked", "--jobs", "2", "--target-dir", target], scratch);
  await copyFile(join(target, "debug", tool), join(import.meta.dir, ".native-oracle"));
  console.log(`Built Wasmtime ABI registration observer from Starstream ${revision}`);
} finally {
  await rm(scratch, { recursive: true, force: true });
}
