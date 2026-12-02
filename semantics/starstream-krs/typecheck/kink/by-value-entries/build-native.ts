import assert from "node:assert/strict";
import { copyFile, mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { packageDirectory, pin, repository } from "./fixture";

const executable = "starstream-pinned-by-value-entry-oracle";
const ledger = join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle");
const scratch = await mkdtemp(join(tmpdir(), "starstream-by-value-oracle-"));

async function run(command: string[], cwd: string, env = Bun.env) {
  const child = Bun.spawn(command, { cwd, env, stdout: "inherit", stderr: "inherit" });
  assert.equal(await child.exited, 0, `${command[0]} failed for the pinned by-value template observer`);
}

type Dependency = { name: string; version: string; source?: string; checksum?: string };
type Lock = { package: Dependency[] };
const identity = ({ name, version, source, checksum }: Dependency) => JSON.stringify([name, version, source, checksum]);

try {
  const source = Bun.env.STARSTREAM_PINNED_REPO
    ? resolve(Bun.env.STARSTREAM_PINNED_REPO)
    : join(scratch, "starstream");
  if (!Bun.env.STARSTREAM_PINNED_REPO) {
    await mkdir(source);
    const tar = join(scratch, "source.tar");
    await run(["git", "archive", "--format=tar", "--output", tar, pin], repository);
    await run(["tar", "-xf", tar], source);
  } else {
    // The override reuses an existing archive for an incremental native build.
    for (const file of [
      "Cargo.toml", "starstream-proving-runtime/tests/common/compile.rs",
      "starstream-proving-runtime/src/templates.rs", "starstream-proving-runtime/src/coordinator_abi.rs",
      "starstream-compiler/src/lib.rs", "starstream-to-wasm/src/lib.rs",
    ]) {
      const blob = Bun.spawnSync(["git", "show", `${pin}:${file}`], { cwd: repository });
      assert.equal(blob.exitCode, 0, blob.stderr.toString());
      const archived = Buffer.from(await Bun.file(join(source, file)).bytes());
      if (file === "Cargo.toml") {
        const workspace = { ...Bun.TOML.parse(archived.toString()) } as { workspace: { members?: string[] } };
        const pinned = { ...Bun.TOML.parse(blob.stdout.toString()) } as { workspace: { members?: string[] } };
        delete workspace.workspace.members;
        delete pinned.workspace.members;
        assert.deepEqual(workspace, pinned, "Pinned workspace dependency definitions differ");
      } else {
        assert.deepEqual(archived, blob.stdout, `Pinned archive differs for ${file}`);
      }
    }
  }

  const inputManifest = await Bun.file(join(ledger, "Cargo.toml")).text();
  const inputLock = await Bun.file(join(ledger, "Cargo.lock")).text();
  const manifest = inputManifest
    .replace(/^name = "starstream-ledger-handoff-oracle"$/m, `name = "${executable}"`)
    .replace(/path = "(?:\.\.\/)+([^"]+)"/g, (_entry, crate) => `path = ${JSON.stringify(join(source, crate))}`);
  assert.notEqual(manifest, inputManifest, "Expected to reuse the standalone ledger observer manifest");
  assert.ok(!/path = "\.\.\//.test(manifest), "Expected all local native crates to use the pinned source");
  await mkdir(join(scratch, "src"));
  await Promise.all([
    Bun.write(join(scratch, "Cargo.toml"), manifest + '\nwit-parser = "0.263.0"\n'),
    Bun.write(join(scratch, "Cargo.lock"), inputLock),
    copyFile(join(source, "rust-toolchain.toml"), join(scratch, "rust-toolchain.toml")),
    copyFile(join(import.meta.dir, "native.rs"), join(scratch, "src/main.rs")),
  ]);

  const target = Bun.env.CARGO_TARGET_DIR ? resolve(Bun.env.CARGO_TARGET_DIR) : join(scratch, "target");
  await run(["cargo", "build", "--offline", "--jobs", "2", "--target-dir", target], scratch, {
    ...Bun.env, STARSTREAM_PINNED_REPO: source,
  });
  const external = new Set((Bun.TOML.parse(inputLock) as Lock).package.filter((pkg) => pkg.source).map(identity));
  const outputLock = Bun.TOML.parse(await Bun.file(join(scratch, "Cargo.lock")).text()) as Lock;
  for (const pkg of outputLock.package) {
    if (pkg.source) assert.ok(external.has(identity(pkg)), `Dependency differs from the ledger oracle lock: ${pkg.name} ${pkg.version}`);
  }
  await copyFile(join(target, "debug", executable), join(import.meta.dir, ".native-oracle"));
  console.log(`Built by-value template observer from Starstream ${pin}`);
} finally {
  await rm(scratch, { recursive: true, force: true });
}
