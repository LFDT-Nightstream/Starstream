import { copyFile, mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { stringify } from "smol-toml";
import { readToml } from "../../../kink-evidence";
import { nativeOracle, repository, revision } from "./fixture";

type Dependency = { name: string; version: string; source?: string; checksum?: string };
type Lock = { package: Dependency[] };
type Manifest = { workspace: { members: string[]; "default-members"?: string[] } };
const executable = "starstream-pinned-host-token-mint-oracle";
const crates = ["starstream-types", "starstream-compiler", "starstream-wasm-opt", "starstream-to-wasm", "starstream-runtime"];

async function run(command: string[], cwd: string) {
  const child = Bun.spawn(command, { cwd, stdout: "inherit", stderr: "inherit" });
  if (await child.exited !== 0) throw new Error(`${command[0]} failed for the pinned host token mint observer`);
}

function dependencyIdentity({ name, version, source, checksum }: Dependency) {
  return JSON.stringify([name, version, source, checksum]);
}

const scratch = await mkdtemp(join(tmpdir(), "starstream-host-token-mint-oracle-"));
try {
  const archive = join(scratch, "source.tar");
  await run(["git", "archive", "--output", archive, revision, "Cargo.toml", "Cargo.lock",
    "rust-toolchain.toml", "docs/errors", "docs/warnings", ...crates], repository);
  await run(["tar", "-xf", archive], scratch);
  const manifestPath = join(scratch, "Cargo.toml");
  const lockPath = join(scratch, "Cargo.lock");
  const [manifest, lock] = await Promise.all([readToml<Manifest>(manifestPath), readToml<Lock>(lockPath)]);
  manifest.workspace.members = [...crates, executable];
  delete manifest.workspace["default-members"];
  const tool = join(scratch, executable);
  await mkdir(join(tool, "src"), { recursive: true });
  await Promise.all([
    Bun.write(manifestPath, stringify(manifest)),
    copyFile(join(import.meta.dir, "native.rs"), join(tool, "src/main.rs")),
    copyFile(join(scratch, "starstream-runtime/tests/common/mod.rs"), join(tool, "src/runtime_common.rs")),
    Bun.write(join(tool, "Cargo.toml"), `[package]
name = "${executable}"
version = "0.1.0"
edition.workspace = true
publish = false

[dependencies]
serde_json.workspace = true
sha2.workspace = true
starstream-compiler.workspace = true
starstream-runtime.workspace = true
starstream-to-wasm.workspace = true
tokio = { workspace = true, features = ["macros", "rt"] }
tracing.workspace = true
wasmtime.workspace = true
`),
  ]);

  const target = Bun.env.CARGO_TARGET_DIR ? resolve(Bun.env.CARGO_TARGET_DIR) : join(scratch, "target");
  await run(["cargo", "build", "--offline", "--jobs", "2", "--target-dir", target, "-p", executable], scratch);
  const pinned = new Set(lock.package.map(dependencyIdentity));
  for (const dependency of (await readToml<Lock>(lockPath)).package) {
    if (dependency.name !== executable && !pinned.has(dependencyIdentity(dependency))) {
      throw new Error(`Cargo resolved a dependency outside the pinned lock: ${dependency.name} ${dependency.version}`);
    }
  }
  await copyFile(join(target, "debug", executable), nativeOracle);
  console.log(`Built host token mint observer from Starstream ${revision}`);
} finally {
  await rm(scratch, { recursive: true, force: true });
}
