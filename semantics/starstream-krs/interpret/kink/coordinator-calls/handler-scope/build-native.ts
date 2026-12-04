import assert from "node:assert/strict";
import { copyFile, mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { frozenObserverSource } from "../../../../kink-evidence";
import { definitions, packageDirectory, repository } from "./fixture";

const pin = definitions.revision;

const executable = "starstream-pinned-coordinator-handler-scope-oracle";
const ledger = join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle");
const scratch = await mkdtemp(join(tmpdir(), "starstream-coordinator-scope-oracle-"));

async function run(command: string[], cwd: string, env = Bun.env) {
  const child = Bun.spawn(command, { cwd, env, stdout: "inherit", stderr: "inherit" });
  assert.equal(await child.exited, 0, `${command[0]} failed for the pinned coordinator handler scope observer`);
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
  const base = frozenObserverSource("semantics/starstream-krs/interpret/kink/coordinator-calls/native.rs",
    "4e767c325ab79760defdf06a23eeb14b66d11fed7c49cd2660c9f649a9ee6db9").toString();
  const extension = await Bun.file(join(import.meta.dir, "native-scope.rs")).text();
  const pinnedHarness = join(source, "starstream-proving-runtime/tests/common/mod.rs");
  const fixture = join(packageDirectory, "integration/src/bin/starstream-native-oracle/fixture.rs");
  await mkdir(join(scratch, "src"));
  await Promise.all([
    Bun.write(join(scratch, "Cargo.toml"), manifest),
    Bun.write(join(scratch, "Cargo.lock"), inputLock),
    copyFile(join(source, "rust-toolchain.toml"), join(scratch, "rust-toolchain.toml")),
    Bun.write(join(scratch, "src/coordinator_calls.rs"), base + "\n" + extension),
    Bun.write(join(scratch, "src/main.rs"), `#[path = ${JSON.stringify(pinnedHarness)}]
#[allow(unexpected_cfgs, unused_imports)]
mod proving_harness;
#[path = ${JSON.stringify(fixture)}]
mod fixture;
mod coordinator_calls;

#[tokio::main(flavor = "current_thread")]
async fn main() -> anyhow::Result<()> {
    let request: serde_json::Value = serde_json::from_reader(std::io::stdin().lock())?;
    anyhow::ensure!(request["protocol"] == "kink-implementation/6", "unsupported KINK protocol");
    anyhow::ensure!(std::env::args().nth(1).as_deref() == Some("--coordinator-calls"), "unsupported mode");
    let answer = coordinator_calls::observe_raw(&request["inputs"]).await?;
    serde_json::to_writer(std::io::stdout().lock(), &answer)?;
    Ok(())
}
`),
  ]);

  const target = Bun.env.CARGO_TARGET_DIR ? resolve(Bun.env.CARGO_TARGET_DIR) : join(scratch, "target");
  await run(["cargo", "build", "--offline", "--jobs", "2", "--target-dir", target], scratch);
  const external = new Set((Bun.TOML.parse(inputLock) as Lock).package.filter((pkg) => pkg.source).map(identity));
  const outputLock = Bun.TOML.parse(await Bun.file(join(scratch, "Cargo.lock")).text()) as Lock;
  for (const pkg of outputLock.package) {
    if (pkg.source) assert.ok(external.has(identity(pkg)), `Dependency differs from the ledger oracle lock: ${pkg.name} ${pkg.version}`);
  }
  await copyFile(join(target, "debug", executable), join(import.meta.dir, ".native-oracle"));
  console.log(`Built coordinator handler scope observer from Starstream ${pin}`);
} finally {
  await rm(scratch, { recursive: true, force: true });
}
