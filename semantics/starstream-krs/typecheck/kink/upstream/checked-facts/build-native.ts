import { chmod, copyFile, mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { parseArgs } from "node:util";
import { stringify } from "smol-toml";
import { readToml } from "../../../../kink-evidence.ts";

type Package = { name: string; version: string; source?: string; checksum?: string };
type Lock = { package: Package[] };
type Manifest = { workspace: { members: string[]; "default-members"?: string[] } };

const directory = import.meta.dir;
const repository = resolve(directory, "../../../../../..");
const { values: { codegen, revision }, positionals: inputs } = parseArgs({
  args: Bun.argv.slice(2),
  options: { codegen: { type: "boolean" }, revision: { type: "string" } },
  allowPositionals: true,
});
const executable = codegen ? "starstream-codegen-oracle" : "starstream-checked-facts-oracle";
const nativeCrates = ["starstream-compiler", "starstream-types"];
if (codegen) nativeCrates.push("starstream-to-wasm", "starstream-wasm-opt", "starstream-runtime");
if (inputs.length !== 0 && inputs.length !== 2) {
  throw new Error("Usage: bun build-native.ts [--codegen] [--revision <commit-id>] [<Rust observer source> <output executable>]");
}
if (codegen && inputs.length === 0) throw new Error("Codegen mode requires observer source and output");
const source = inputs[0] === undefined ? join(directory, "native.rs") : resolve(inputs[0]);
const binary = inputs[1] === undefined ? join(directory, ".native-oracle") : resolve(inputs[1]);

async function run(command: string[], cwd: string, env?: Record<string, string | undefined>) {
  const result = await Bun.spawn(command, { cwd, env, stdout: "inherit", stderr: "inherit" }).exited;
  if (result !== 0) throw new Error(`${command.join(" ")} exited with ${result}`);
}

function packageIdentity({ name, version, source, checksum }: Package): string {
  return JSON.stringify([name, version, source, checksum]);
}

const { target: auditTarget } = await readToml<{ target: string }>(join(directory, "../../../../docs/kink-upstream-migration.toml"));
const target = revision ?? auditTarget;
if (!/^[0-9a-f]{40}$/.test(target)) throw new Error("Expected an exact Starstream commit ID");
const scratch = await mkdtemp(join(tmpdir(), "starstream-checked-facts-oracle-"));
try {
  const archive = join(scratch, "source.tar");
  await run(["git", "archive", "--output", archive, target,
    "Cargo.toml", "Cargo.lock", "rust-toolchain.toml", ...nativeCrates, "docs/errors", "docs/warnings",
  ], repository);
  // A shared Cargo target can contain local crates from a different source revision.
  await run(["tar", "-m", "-xf", archive], scratch);

  const manifestPath = join(scratch, "Cargo.toml");
  const lockPath = join(scratch, "Cargo.lock");
  const [manifest, original] = await Promise.all([readToml<Manifest>(manifestPath), readToml<Lock>(lockPath)]);
  manifest.workspace.members = [...nativeCrates, executable];
  delete manifest.workspace["default-members"];
  const tool = join(scratch, executable);
  await mkdir(join(tool, "src"), { recursive: true });
  await Promise.all([
    Bun.write(manifestPath, stringify(manifest)),
    copyFile(source, join(tool, "src/main.rs")),
    Bun.write(join(tool, "Cargo.toml"), `[package]
name = "${executable}"
version = "0.0.0"
edition.workspace = true
publish = false

[dependencies]
miette.workspace = true
serde_json.workspace = true
starstream-compiler.workspace = true
starstream-types.workspace = true
${codegen ? "starstream-to-wasm.workspace = true\n" : ""}`),
  ]);
  const targetDirectory = Bun.env.CARGO_TARGET_DIR ? resolve(Bun.env.CARGO_TARGET_DIR) : join(scratch, "target");
  await run(["cargo", "build", "--offline", ...(codegen ? [] : ["--release"]), "-p", executable], scratch, {
    ...Bun.env,
    CARGO_TARGET_DIR: targetDirectory,
  });
  const pinned = new Set(original.package.map(packageIdentity));
  const retained = await readToml<Lock>(lockPath);
  for (const dependency of retained.package) {
    if (dependency.name !== executable && !pinned.has(packageIdentity(dependency))) {
      throw new Error(`Compiler dependency differs from the pinned lock: ${dependency.name} ${dependency.version}`);
    }
  }
  await copyFile(join(targetDirectory, codegen ? "debug" : "release", executable), binary);
  await chmod(binary, 0o755);
  console.log(`Built ${executable} from Starstream ${target}`);
} finally {
  await rm(scratch, { recursive: true, force: true });
}
