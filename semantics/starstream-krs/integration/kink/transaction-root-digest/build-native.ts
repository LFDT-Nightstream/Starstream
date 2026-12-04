import assert from "node:assert/strict";
import { mkdir } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";

const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const repository = resolve(import.meta.dir, "../../../../..");
const [archivePath, outputPath] = Bun.argv.slice(2);
assert.ok(archivePath && outputPath, "Usage: bun build-native.ts <pinned archive> <scratch output>");
const archive = resolve(archivePath);
const output = resolve(outputPath);
const crates = ["starstream-interleaving-prover", "starstream-interleaving-spec"];
const paths = ["Cargo.toml", "Cargo.lock", "rust-toolchain.toml", ...crates];
const tree = Bun.spawnSync(["git", "-C", repository, "ls-tree", "-rz", pin, "--", ...paths]);
assert.equal(tree.exitCode, 0, tree.stderr.toString());
for (const entry of tree.stdout.toString().split("\0").filter(Boolean)) {
  const [metadata, path] = entry.split("\t");
  const [mode, kind, hash] = metadata.split(" ");
  assert.ok(mode.startsWith("100") && kind === "blob", path);
  const bytes = await Bun.file(join(archive, path)).bytes();
  const actual = new Bun.CryptoHasher("sha1").update(`blob ${bytes.length}\0`).update(bytes).digest("hex");
  assert.equal(actual, hash, `Archive differs from ${pin} for ${path}`);
}
const generated = Bun.spawnSync(["bun", join(import.meta.dir, "../proof-inputs/digest/export-example.ts"), "--precircuit"]);
assert.equal(generated.exitCode, 0, generated.stderr.toString());
assert.ok(generated.stdout.toString().startsWith(`// Proof-free observer for Starstream ${pin}.\n`));
await mkdir(output, { recursive: true });
const source = join(output, "native.rs");
await Bun.write(source, generated.stdout);

const cargo = Bun.spawnSync(["cargo", "build", "--offline", "--locked", "--jobs", "2",
  "-p", crates[0], "--message-format=json"], { cwd: archive, stderr: "inherit" });
assert.equal(cargo.exitCode, 0, "Pinned library build failed");
type Artifact = { reason: string; target?: { name: string }; filenames?: string[] };
const artifacts = cargo.stdout.toString().trim().split("\n").map(line => JSON.parse(line) as Artifact);
const names = ["neo_application", "neo_math", "p3_field", "serde_json", ...crates.map(name => name.replaceAll("-", "_"))];
const libraries = names.map(name => {
  const files = new Set(artifacts.filter(row => row.reason === "compiler-artifact" && row.target?.name === name)
    .flatMap(row => row.filenames ?? []).filter(path => path.endsWith(".rlib")));
  assert.equal(files.size, 1, `Expected one pinned library for ${name}`);
  return { name, path: [...files][0] };
});
const directories = [...new Set(libraries.map(library => dirname(library.path)))];
const binary = join(output, "starstream-digest-boundary-oracle");
const result = Bun.spawnSync(["rustc", "--edition=2024", source,
  ...directories.flatMap(path => ["-L", `dependency=${path}`]),
  ...libraries.flatMap(({ name, path }) => ["--extern", `${name}=${path}`]), "-o", binary],
{ cwd: archive, stdout: "inherit", stderr: "inherit" });
assert.equal(result.exitCode, 0);
console.log(binary);
