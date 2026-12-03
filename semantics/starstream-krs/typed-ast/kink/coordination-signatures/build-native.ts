import assert from "node:assert/strict";
import { copyFile, mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { stringify } from "smol-toml";
import { readToml } from "../../../kink-evidence";
import { pin, repository } from "./fixture";

type Manifest = { workspace: { members: string[]; "default-members"?: string[] } };
type Dependency = { name: string; version: string; source?: string; checksum?: string };
type Lock = { package: Dependency[] };

const [mode, ...extra] = Bun.argv.slice(2);
assert.ok(!extra.length && (mode === undefined || mode === "--prepare-only"),
  "Usage: bun build-native.ts [--prepare-only]");

const executable = "starstream-main-script-value-oracle";
const crates = ["starstream-runtime", "starstream-compiler", "starstream-types", "starstream-to-wasm", "starstream-wasm-opt"];

async function run(command: string[], cwd: string) {
  const child = Bun.spawn(command, { cwd, stdout: "inherit", stderr: "inherit" });
  assert.equal(await child.exited, 0, command.join(" "));
}

function identity({ name, version, source, checksum }: Dependency) {
  return JSON.stringify([name, version, source, checksum]);
}

const scratch = await mkdtemp(join(tmpdir(), "starstream-coordination-signature-native-"));
try {
  const archive = join(scratch, "source.tar");
  await run(["git", "archive", "--output", archive, pin, "Cargo.toml", "Cargo.lock", "rust-toolchain.toml",
    "docs/errors", "docs/warnings", ...crates], repository);
  await run(["tar", "-xf", archive], scratch);
  const manifestPath = join(scratch, "Cargo.toml");
  const lockPath = join(scratch, "Cargo.lock");
  const [manifest, pinnedLock] = await Promise.all([readToml<Manifest>(manifestPath), readToml<Lock>(lockPath)]);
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
anyhow.workspace = true
miette = { workspace = true, features = ["fancy"] }
serde_json.workspace = true
sha2.workspace = true
starstream-compiler.workspace = true
starstream-runtime.workspace = true
starstream-to-wasm.workspace = true
tracing.workspace = true
wasmtime.workspace = true
`),
  ]);

  await run(["cargo", "update", "--workspace", "--quiet"], scratch);
  const pinned = new Set(pinnedLock.package.map(identity));
  const resolved = await readToml<Lock>(lockPath);
  for (const dependency of resolved.package) {
    if (dependency.name !== executable) {
      assert.ok(pinned.has(identity(dependency)),
        `Cargo selected a dependency outside ${pin}: ${dependency.name} ${dependency.version}`);
    }
  }

  if (mode === "--prepare-only") {
    console.log(`Verified pinned workspace and ${resolved.package.length - 1} dependencies at ${pin}`);
  } else {
    const target = Bun.env.CARGO_TARGET_DIR ? resolve(Bun.env.CARGO_TARGET_DIR) : join(scratch, "target");
    await run(["cargo", "build", "--locked", "--jobs", "2", "--target-dir", target, "-p", executable], scratch);
    await copyFile(join(target, "debug", executable), join(import.meta.dir, ".native-oracle"));
    console.log(`Built native coordination signature observer at ${pin}`);
  }
} finally {
  await rm(scratch, { recursive: true, force: true });
}
