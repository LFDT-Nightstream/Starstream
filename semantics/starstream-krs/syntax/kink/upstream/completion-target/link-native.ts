import { dirname, join, resolve } from "node:path";

const [archivePath, artifactPath, hexPath, outputPath] = Bun.argv.slice(2);
if (!archivePath || !artifactPath || !hexPath) {
  throw new Error("Usage: bun link-native.ts <frozen native workspace> <Cargo artifacts JSONL> <hex rlib> [output]");
}
const archive = resolve(archivePath);
const repository = Bun.env.STARSTREAM_NATIVE_REPOSITORY ?? resolve(import.meta.dir, "../../../../../..");
const output = resolve(outputPath ?? join(import.meta.dir, ".native-parser"));
const { starstream: nativePin } = Bun.TOML.parse(await Bun.file(join(import.meta.dir, "SOURCES.toml")).text()) as { starstream: string };
const hash = async (path: string) => Bun.CryptoHasher.hash("sha256", await Bun.file(path).bytes(), "hex");

function run(command: string[], cwd: string): Buffer {
  const result = Bun.spawnSync(command, { cwd, stdout: "pipe", stderr: "pipe" });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  return result.stdout;
}
const git = (...args: string[]) => run(["git", ...args], repository);
const paths = git("ls-tree", "-rz", "--name-only", nativePin, "--", "starstream-compiler",
  "starstream-types", "docs/errors", "docs/warnings", "rust-toolchain.toml").toString().split("\0").filter(Boolean);
for (const path of paths) {
  const bytes = Buffer.from(await Bun.file(join(archive, path)).bytes());
  if (!bytes.equals(git("show", `${nativePin}:${path}`))) throw new Error(`Frozen native file differs: ${path}`);
}

type Dependency = { name: string; version: string; source?: string; checksum?: string };
const identity = ({ name, version, source, checksum }: Dependency) => JSON.stringify([name, version, source, checksum]);
const pinned = Bun.TOML.parse(git("show", `${nativePin}:Cargo.lock`).toString()) as { package: Dependency[] };
const cached = Bun.TOML.parse(await Bun.file(join(archive, "Cargo.lock")).text()) as { package: Dependency[] };
const identities = new Set(pinned.package.map(identity));
if (cached.package.some(pkg => !identities.has(identity(pkg)))) throw new Error("Frozen Cargo dependency identity changed");

type Artifact = { reason: string; target: { name: string }; features: string[]; manifest_path: string; filenames: string[] };
const artifacts = (await Bun.file(artifactPath).text()).trim().split("\n").map(line => JSON.parse(line) as Artifact);
const libraries = ["starstream_compiler", "starstream_types", "serde_json", "serde"].map((name) => {
  const candidates = artifacts.filter(row => row.reason === "compiler-artifact" && row.target.name === name &&
    (name !== "serde" || row.features.includes("derive")));
  if (name.startsWith("starstream_") &&
      candidates.some(row => row.manifest_path !== join(archive, name.replaceAll("_", "-"), "Cargo.toml"))) {
    throw new Error(`Unexpected Cargo source for ${name}`);
  }
  const files = candidates.flatMap(row => row.filenames).filter(path => path.endsWith(".rlib"));
  if (files.length !== 1) throw new Error(`Expected one Cargo library for ${name}`);
  return [name, files[0]] as const;
});
const source = join(import.meta.dir, "native.rs");
run(["rustc", "--edition=2024", "-C", "debuginfo=0", "-L", `dependency=${dirname(libraries[0][1])}`,
  ...libraries.flatMap(([name, path]) => ["--extern", `${name}=${path}`]),
  "--extern", `hex=${resolve(hexPath)}`, source, "-o", output], archive);
await Bun.write(output + ".provenance.json", JSON.stringify({
  nativePin, observerSha256: await hash(output), verifiedNativeFiles: paths.length,
  nativeAdapterSha256: await hash(join(import.meta.dir, "../../native-ast.rs")),
  artifactReceiptSha256: await hash(artifactPath), hexSha256: await hash(hexPath),
}, null, 2) + "\n");
