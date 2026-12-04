import assert from "node:assert/strict";
import { cp, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";

const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const [archive, output] = Bun.argv.slice(2);
assert.ok(archive && output, "Usage: bun build-native.ts <pinned archive> <output executable>");
const repository = Bun.env.STARSTREAM_REPOSITORY ?? resolve(import.meta.dir, "../../../..");
const crate = "starstream-interleaving-spec";
const tree = Bun.spawnSync(["git", "-C", repository, "ls-tree", "-rz", pin, "--",
  "Cargo.toml", "Cargo.lock", "rust-toolchain.toml", crate]);
assert.equal(tree.exitCode, 0, tree.stderr.toString());
for (const entry of tree.stdout.toString().split("\0").filter(Boolean)) {
  const [metadata, path] = entry.split("\t");
  const [, kind, hash] = metadata.split(" ");
  assert.equal(kind, "blob");
  const bytes = await Bun.file(join(archive, path)).bytes();
  const actual = new Bun.CryptoHasher("sha1").update(`blob ${bytes.length}\0`).update(bytes).digest("hex");
  assert.equal(actual, hash, `Incorrect pinned source at ${path}`);
}

// Keep the exact crate and dependencies while pruning unrelated workspace members.
const scratch = await mkdtemp(join(tmpdir(), "starstream-pure-interleaver-"));
try {
  const manifest = await Bun.file(join(archive, "Cargo.toml")).text();
  const members = /^members = \[\n[\s\S]*?^\]/m;
  assert.match(manifest, members);
  await Promise.all([
    cp(join(archive, crate), join(scratch, crate), { recursive: true }),
    cp(join(archive, "rust-toolchain.toml"), join(scratch, "rust-toolchain.toml")),
    cp(join(archive, "Cargo.lock"), join(scratch, "Cargo.lock")),
    Bun.write(join(scratch, "Cargo.toml"), manifest.replace(members, `members = ["${crate}"]`)),
  ]);
  const prune = Bun.spawnSync(["cargo", "metadata", "--offline", "--format-version", "1"], {
    cwd: scratch, stderr: "inherit",
  });
  assert.equal(prune.exitCode, 0, "Pinned pure interleaver dependencies are unavailable");
  type Package = { name: string; version: string; source?: string; checksum?: string };
  const identities = async (root: string) => {
    const { package: packages } = Bun.TOML.parse(await Bun.file(join(root, "Cargo.lock")).text()) as { package: Package[] };
    return packages.map(({ name, version, source, checksum }) => JSON.stringify([name, version, source, checksum]));
  };
  const pinned = new Set(await identities(archive));
  for (const dependency of await identities(scratch)) {
    assert.ok(pinned.has(dependency), `Unpinned native dependency: ${dependency}`);
  }
  const cargo = Bun.spawnSync(["cargo", "build", "--offline", "--locked", "--jobs", "2",
    "-p", crate, "--message-format=json"], { cwd: scratch, stderr: "inherit" });
  assert.equal(cargo.exitCode, 0, "Pinned interleaver build failed");
  type Artifact = { reason: string; target?: { name: string }; filenames?: string[] };
  const artifacts = cargo.stdout.toString().trim().split("\n").map(line => JSON.parse(line) as Artifact);
  const libraries = ["starstream_interleaving_spec", "serde_json"].map(name => {
    const paths = new Set(artifacts.filter(row => row.reason === "compiler-artifact" && row.target?.name === name)
      .flatMap(row => row.filenames ?? []).filter(path => path.endsWith(".rlib")));
    assert.equal(paths.size, 1, `Expected one pinned library for ${name}`);
    return { name, path: [...paths][0] };
  });
  const directories = [...new Set(libraries.map(({ path }) => dirname(path)))];
  const result = Bun.spawnSync(["rustc", "--edition=2024", join(import.meta.dir, "native.rs"),
    ...directories.flatMap(path => ["-L", `dependency=${path}`]),
    ...libraries.flatMap(({ name, path }) => ["--extern", `${name}=${path}`]), "-o", resolve(output)], {
    cwd: scratch, stdout: "inherit", stderr: "inherit",
  });
  assert.equal(result.exitCode, 0, "Pinned observer link failed");
} finally {
  await rm(scratch, { recursive: true, force: true });
}
