import { copyFile, mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { stringify } from "smol-toml";
import { readToml } from "../../../kink-evidence";
import type { ReferenceTarget } from "../../../upstream-reference-presence";

type Workspace = { workspace: { members: string[]; "default-members"?: string[] } };
type Package = { name: string; version: string; source?: string; checksum?: string };
type Lock = { package: Package[] };

const workspace = resolve(import.meta.dir, "../../..");
const repository = resolve(workspace, "../..");
const { reference_target: { starstream: revision } } = await readToml<{ reference_target: ReferenceTarget }>(
  join(workspace, "docs/semantics-roadmap.toml"),
);
const executable = "starstream-pinned-host-failure-oracle";
const crates = ["starstream-runtime", "starstream-compiler", "starstream-types", "starstream-to-wasm", "starstream-wasm-opt"];

async function run(command: string[], cwd: string) {
  const result = Bun.spawn(command, { cwd, stdout: "inherit", stderr: "inherit" });
  if (await result.exited !== 0) throw new Error(`${command[0]} failed for the pinned host failure observer`);
}

function identity({ name, version, source, checksum }: Package) {
  return JSON.stringify([name, version, source, checksum]);
}

const scratch = await mkdtemp(join(tmpdir(), "starstream-host-failure-"));
try {
  const archive = join(scratch, "source.tar");
  await run(["git", "archive", "--output", archive, revision, "Cargo.toml", "Cargo.lock",
    "rust-toolchain.toml", "docs/errors", "docs/warnings", ...crates], repository);
  await run(["tar", "-xf", archive], scratch);

  const manifestPath = join(scratch, "Cargo.toml");
  const lockPath = join(scratch, "Cargo.lock");
  const [manifest, lock] = await Promise.all([readToml<Workspace>(manifestPath), readToml<Lock>(lockPath)]);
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
  const pinned = new Set(lock.package.map(identity));
  for (const dependency of (await readToml<Lock>(lockPath)).package) {
    if (dependency.name !== executable && !pinned.has(identity(dependency))) {
      throw new Error(`Dependency differs from the pinned lock: ${dependency.name} ${dependency.version}`);
    }
  }
  await copyFile(join(target, "debug", executable), join(import.meta.dir, ".native-oracle"));
} finally {
  await rm(scratch, { recursive: true, force: true });
}
