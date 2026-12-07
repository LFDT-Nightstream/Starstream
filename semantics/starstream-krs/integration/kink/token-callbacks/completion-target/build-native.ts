import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { copyFile, mkdir, mkdtemp, readlink, realpath, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { loadSource, nativePaths, pin, provenance, repository, sources } from "./provenance";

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

const temporary = await mkdtemp(join(tmpdir(), "starstream-token-mint-load-observer-"));
try {
  const pinnedLock = Bun.TOML.parse(git("show", `${pin}:Cargo.lock`)) as Lock;
  const archiveLock = Bun.TOML.parse(await Bun.file(join(archive, "Cargo.lock")).text()) as Lock;
  const identity = ({ name, version, source, checksum }: Package) => JSON.stringify([name, version, source, checksum]);
  const pinnedPackages = new Set(pinnedLock.package.map(identity));
  for (const dependency of archiveLock.package) {
    assert.ok(pinnedPackages.has(identity(dependency)), `Unexpected archive package ${dependency.name}@${dependency.version}`);
  }
  const [hex, ...others] = pinnedLock.package.filter(({ name }) => name === "hex");
  assert.ok(hex?.source && hex.checksum && others.length === 0, "Expected one locked hex package");
  const hexManifest = join(temporary, "deps", "Cargo.toml");
  await mkdir(join(dirname(hexManifest), "src"), { recursive: true });
  await Bun.write(hexManifest, `[package]
name = "starstream-token-observer-deps"
version = "0.0.0"
edition = "2024"

[workspace]

[dependencies]
hex = ${JSON.stringify("=" + hex.version)}
`);
  await Bun.write(join(dirname(hexManifest), "src/lib.rs"), "pub use hex;\n");
  await Bun.write(join(dirname(hexManifest), "Cargo.lock"), `version = 4

[[package]]
name = "hex"
version = ${JSON.stringify(hex.version)}
source = ${JSON.stringify(hex.source)}
checksum = ${JSON.stringify(hex.checksum)}

[[package]]
name = "starstream-token-observer-deps"
version = "0.0.0"
dependencies = ["hex"]
`);

  const libraries = [
    ...artifacts(["test", "--no-run", "-p", "starstream-to-wasm", "--test", "bitwise"]),
    ...artifacts(["build", "--manifest-path", hexManifest]),
  ];
  const names = ["anyhow", "hex", "serde_json", "sha2", "starstream_compiler", "starstream_runtime",
    "starstream_to_wasm", "tokio", "tracing", "wasmtime"];
  const dependencies = names.map(crate => {
    const candidates = libraries.filter(({ reason, target, features }) =>
      reason === "compiler-artifact" && target?.name === crate && (crate !== "anyhow" || features?.includes("std")));
    const paths = new Set(candidates.flatMap(({ filenames = [] }) => filenames).filter(path => path.endsWith(".rlib")));
    assert.equal(paths.size, 1, `Expected one pinned rlib for ${crate}`);
    return [crate, [...paths][0]] as const;
  });
  const output = resolve(destination);
  await mkdir(output, { recursive: true });
  const binaries = nativePaths(output);
  const mint = join(temporary, "mint.rs");
  const load = join(temporary, "load.rs");
  await copyFile(sources.mint, mint);
  await copyFile(sources.launcher, load);
  await Bun.write(join(temporary, "token_load_burn.rs"), loadSource);
  await copyFile(join(archive, "starstream-runtime/tests/common/mod.rs"), join(temporary, "runtime_common.rs"));
  const lookup = [...new Set(dependencies.map(([, path]) => dirname(path)))];
  for (const [source, binary] of [[mint, binaries.mint], [load, binaries.load]]) {
    const build = Bun.spawnSync(["rustc", "--edition=2024", source,
      ...lookup.flatMap(path => ["-L", `dependency=${path}`]),
      ...dependencies.flatMap(([crate, path]) => ["--extern", `${crate}=${path}`]), "-o", binary], {
      cwd: archive, stdout: "inherit", stderr: "inherit",
    });
    assert.equal(build.exitCode, 0, "Pinned runtime observer link failed");
  }
  await Bun.write(join(output, "provenance.json"), JSON.stringify(await provenance(output), null, 2) + "\n");
  console.log(`Built the mint and load observers from ${entries.length} verified source entries at ${pin}`);
} finally {
  await rm(temporary, { recursive: true, force: true });
}
