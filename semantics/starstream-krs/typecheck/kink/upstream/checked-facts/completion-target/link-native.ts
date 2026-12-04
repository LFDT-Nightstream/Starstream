import { dirname, join, resolve } from "node:path";

const [archivePath, artifactPath, outputPath] = Bun.argv.slice(2);
if (!archivePath) throw new Error("Usage: bun link-native.ts <frozen native workspace> [Cargo artifacts JSONL] [output]");
const archive = resolve(archivePath);
const repository = Bun.env.STARSTREAM_NATIVE_REPOSITORY ?? resolve(import.meta.dir, "../../../../../../..");
const output = resolve(outputPath ?? join(import.meta.dir, ".native-oracle"));
const source = join(import.meta.dir, "../native.rs");
const { starstream: nativePin } = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "SOURCES.toml")).text()) as { starstream: string };

function run(command: string[], cwd: string): Buffer {
  const result = Bun.spawnSync(command, { cwd, stdout: "pipe", stderr: "pipe" });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  return result.stdout;
}
const git = (...args: string[]) => run(["git", ...args], repository);
const files = git("ls-tree", "-rz", "--name-only", nativePin, "--", "starstream-compiler",
  "starstream-types", "docs/errors", "docs/warnings", "rust-toolchain.toml").toString().split("\0").filter(Boolean);
for (const path of files) {
  const bytes = Buffer.from(await Bun.file(join(archive, path)).bytes());
  if (!bytes.equals(git("show", `${nativePin}:${path}`))) throw new Error(`Pinned native file differs: ${path}`);
}

type Package = { name: string; version: string; source?: string; checksum?: string };
const identity = ({ name, version, source, checksum }: Package) => JSON.stringify([name, version, source, checksum]);
const pinned = Bun.TOML.parse(git("show", `${nativePin}:Cargo.lock`).toString()) as { package: Package[] };
const reduced = Bun.TOML.parse(await Bun.file(join(archive, "Cargo.lock")).text()) as { package: Package[] };
const dependencies = new Set(pinned.package.map(identity));
if (reduced.package.some(pkg => !dependencies.has(identity(pkg)))) throw new Error("Frozen Cargo package identity changed");

type Artifact = { reason: string; target: { name: string }; filenames: string[]; manifest_path: string };
const artifact = await Bun.file(resolve(artifactPath ?? join(archive, "bitwise-cargo-artifacts.jsonl"))).text();
const records = artifact.trim().split("\n").map(line => JSON.parse(line) as Artifact)
  .filter(row => row.reason === "compiler-artifact");
const libraries = ["serde_json", "starstream_compiler", "starstream_types"].map((name) => {
  const rows = records.filter(row => row.target.name === name);
  if (name.startsWith("starstream_") && rows.some(row => row.manifest_path !== join(archive, name.replaceAll("_", "-"), "Cargo.toml"))) {
    throw new Error(`Unpinned Cargo source for ${name}`);
  }
  const paths = rows.flatMap(row => row.filenames).filter(path => path.endsWith(".rlib"));
  if (paths.length !== 1) throw new Error(`Expected one Cargo library for ${name}`);
  return [name, paths[0]] as const;
});
run(["rustc", "--edition=2024", "-L", `dependency=${dirname(libraries[0][1])}`,
  ...libraries.flatMap(([name, path]) => ["--extern", `${name}=${path}`]), source, "-o", output], archive);
const hash = async (path: string) => Bun.CryptoHasher.hash("sha256", await Bun.file(path).bytes(), "hex");
await Bun.write(output + ".provenance.json", JSON.stringify({
  nativePin, observerSha256: await hash(output), observerSourceSha256: await hash(source),
  artifactReceiptSha256: Bun.CryptoHasher.hash("sha256", artifact, "hex"),
  verifiedNativeFiles: files.length,
}, null, 2) + "\n");
