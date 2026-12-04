import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { copyFile, mkdir, mkdtemp, readlink, realpath, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { nativePaths, nativeSources, pin, provenance, repository } from "./provenance";

type Package = { name: string; version: string; source?: string; checksum?: string };
type Lock = { package: Package[] };
type CargoArtifact = { reason: string; target?: { name: string }; features?: string[]; filenames?: string[] };
const [input, destination] = Bun.argv.slice(2);
assert.ok(input && destination && Bun.argv.length === 4,
  "Usage: bun build-native.ts <prepared pinned archive> <output directory>");
const archive = await realpath(input);
const target = resolve(Bun.env.CARGO_TARGET_DIR ?? join(archive, "target"));

function git(...args: string[]) {
  const run = Bun.spawnSync(["git", "-C", repository, ...args]);
  assert.equal(run.exitCode, 0, run.stderr.toString());
  return run.stdout.toString();
}

const crates = ["starstream-runtime", "starstream-compiler", "starstream-types", "starstream-to-wasm", "starstream-wasm-opt"];
const entries = git("ls-tree", "-rz", pin, "--", ...crates).split("\0").filter(Boolean);
assert.ok(crates.every(crate => entries.some(entry => entry.split("\t")[1]?.startsWith(crate + "/"))));
for (const entry of entries) {
  const [metadata, path] = entry.split("\t");
  const [mode, kind, expected] = metadata.split(" ");
  assert.equal(kind, "blob", path);
  const file = join(archive, path);
  const bytes = mode === "120000" ? Buffer.from(await readlink(file)) : await Bun.file(file).bytes();
  const blob = createHash("sha1").update(`blob ${bytes.length}\0`).update(bytes).digest("hex");
  assert.equal(blob, expected, path);
}

function artifacts(args: string[]): CargoArtifact[] {
  const run = Bun.spawnSync(["cargo", ...args, "--offline", "--locked", "--jobs", "2", "--target-dir", target,
    "--message-format=json"], { cwd: archive, stderr: "inherit" });
  assert.equal(run.exitCode, 0, "Pinned native dependencies failed to build");
  return run.stdout.toString().trim().split("\n").map(line => JSON.parse(line) as CargoArtifact);
}

const pinnedLock = Bun.TOML.parse(git("show", `${pin}:Cargo.lock`)) as Lock;
const archiveLock = Bun.TOML.parse(await Bun.file(join(archive, "Cargo.lock")).text()) as Lock;
const identity = ({ name, version, source, checksum }: Package) => JSON.stringify([name, version, source, checksum]);
const pinnedPackages = new Set(pinnedLock.package.map(identity));
for (const dependency of archiveLock.package) {
  assert.ok(pinnedPackages.has(identity(dependency)), `Unexpected archive package ${dependency.name}@${dependency.version}`);
}

const compiled = artifacts(["test", "--no-run", "-p", "starstream-to-wasm", "--test", "bitwise"]);
const cratesUsed = ["serde", "serde_json", "sha2", "starstream_compiler", "starstream_runtime", "starstream_to_wasm",
  "tokio", "tracing", "wasmtime"];
const dependencies = cratesUsed.map(crate => {
  const candidates = compiled.filter(({ reason, target, features }) =>
    reason === "compiler-artifact" && target?.name === crate && (crate !== "serde" || features?.includes("derive")));
  const paths = new Set(candidates.flatMap(({ filenames = [] }) => filenames).filter(path => path.endsWith(".rlib")));
  assert.equal(paths.size, 1, `Expected one pinned rlib for ${crate}`);
  return [crate, [...paths][0]] as const;
});

const temporary = await mkdtemp(join(tmpdir(), "starstream-score-completion-target-"));
try {
  const output = resolve(destination);
  const main = join(temporary, "main.rs");
  const terminal = join(temporary, "terminal.rs");
  const binaries = nativePaths(output);
  await mkdir(output, { recursive: true });
  await Promise.all([
    copyFile(nativeSources.main, main),
    copyFile(nativeSources.terminal, terminal),
    copyFile(nativeSources.prefix, join(temporary, "load_prefix.rs")),
    copyFile(nativeSources.active, join(temporary, "load_active.rs")),
    copyFile(nativeSources.actions, join(temporary, "load-active-actions.json")),
    copyFile(join(archive, "starstream-runtime/tests/common/mod.rs"), join(temporary, "runtime_common.rs")),
  ]);
  const lookup = [...new Set(dependencies.map(([, path]) => dirname(path)))];
  for (const [source, binary] of [[main, binaries.main], [terminal, binaries.terminal]]) {
    const build = Bun.spawnSync(["rustc", "--edition=2024", source,
      ...lookup.flatMap(path => ["-L", `dependency=${path}`]),
      ...dependencies.flatMap(([crate, path]) => ["--extern", `${crate}=${path}`]), "-o", binary], {
      cwd: archive, stdout: "inherit", stderr: "inherit",
    });
    assert.equal(build.exitCode, 0, "Pinned Score observer link failed");
  }
  await Bun.write(join(output, "provenance.json"), JSON.stringify(await provenance(output), null, 2) + "\n");
  console.log(`Built both Score observers from ${entries.length} verified source entries at ${pin}`);
} finally {
  await rm(temporary, { recursive: true, force: true });
}
