import { dirname, join, resolve } from "node:path";
import { isDeepStrictEqual } from "node:util";
import { packageDirectory } from "../../../../krs-run";
import { nativeTest, revision } from "./fixture";

type Workspace = { workspace: { members: string[]; "default-members"?: string[] } };
type LockedPackage = { name: string; version: string; source?: string; checksum?: string };
type CargoArtifact = { reason: string; target?: { name: string }; filenames?: string[] };
const identity = ({ name, version, source, checksum }: LockedPackage) => JSON.stringify([name, version, source, checksum]);
const hash = async (path: string) => Bun.CryptoHasher.hash("sha256", await Bun.file(path).arrayBuffer(), "hex");

const [archivePath, outputPath] = Bun.argv.slice(2);
if (!archivePath) throw new Error("Usage: bun build-native.ts <frozen native workspace> [observer path]");
const archive = resolve(archivePath);
const output = resolve(outputPath ?? join(import.meta.dir, ".native-oracle"));
const repository = Bun.env.STARSTREAM_NATIVE_REPOSITORY ?? resolve(packageDirectory, "../..");
function run(command: string[], cwd: string, env?: Record<string, string | undefined>) {
  const result = Bun.spawnSync(command, { cwd, env, stdout: "pipe", stderr: "pipe" });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  return result.stdout;
}
const git = (...args: string[]) => run(["git", ...args], repository);
const pinnedLock = Bun.TOML.parse(git("show", `${revision}:Cargo.lock`).toString()) as { package: LockedPackage[] };
const manifest = Bun.TOML.parse(await Bun.file(join(archive, "Cargo.toml")).text()) as Workspace;
const original = Bun.TOML.parse(git("show", `${revision}:Cargo.toml`).toString()) as Workspace;
const normalize = (manifest: Workspace) => {
  const { members, "default-members": defaultMembers, ...workspace } = manifest.workspace;
  return { ...manifest, workspace };
};
if (manifest.workspace.members.some((member) => !original.workspace.members.includes(member)) ||
    !isDeepStrictEqual(normalize(manifest), normalize(original))) {
  throw new Error("Only workspace member selection may differ from the pinned manifest");
}
const paths = git("ls-tree", "-rz", "--name-only", revision, "--", "rust-toolchain.toml", "docs/errors",
  "docs/warnings", nativeTest, ...manifest.workspace.members.flatMap((member) => [
    join(member, "Cargo.toml"), join(member, "build.rs"), join(member, "src"),
  ])).toString().split("\0").filter(Boolean);
if (!paths.includes(nativeTest)) throw new Error("Archive lacks the exact native bitwise test harness");
for (const path of paths) {
  const source = Buffer.from(await Bun.file(join(archive, path)).bytes());
  if (!source.equals(git("show", `${revision}:${path}`))) throw new Error(`Pinned source differs: ${path}`);
}
const frozen = new Set(pinnedLock.package.map(identity));
const archiveLock = Bun.TOML.parse(await Bun.file(join(archive, "Cargo.lock")).text()) as { package: LockedPackage[] };
if (archiveLock.package.some((dependency) => !frozen.has(identity(dependency)))) {
  throw new Error("Native archive changed dependency identities");
}

const artifacts = run(["cargo", "test", "--offline", "--locked", "--jobs", "2", "-p", "starstream-to-wasm", "--test", "bitwise",
  "--no-run", "--message-format=json"], archive).toString().trim().split("\n").map((line) =>
  JSON.parse(line) as CargoArtifact).filter((message) => message.reason === "compiler-artifact");
const nativeDependencies = ["serde_json", "starstream_compiler", "starstream_to_wasm", "wasmtime"].map((name) => {
  const libraries = artifacts.filter(({ target }) => target?.name === name)
    .flatMap(({ filenames }) => filenames ?? []).filter((path) => path.endsWith(".rlib"));
  if (libraries.length !== 1) throw new Error(`Expected one native artifact for ${name}`);
  return [name, libraries[0]] as const;
});
const nativeSource = join(import.meta.dir, "native.rs");
run(["rustc", "--edition=2024", "-L", `dependency=${dirname(nativeDependencies[0][1])}`,
  ...nativeDependencies.flatMap(([name, path]) => ["--extern", `${name}=${path}`]),
  nativeSource, "-o", output], archive, { ...Bun.env, STARSTREAM_PINNED_BITWISE_TEST: join(archive, nativeTest) });
const provenance = {
  nativePin: revision,
  observerSha256: await hash(output),
  nativeSourceSha256: await hash(nativeSource),
  nativeHarnessSha256: await hash(join(archive, nativeTest)),
  nativeLockSha256: await hash(join(archive, "Cargo.lock")),
  verifiedSourceBlobs: paths.length,
  dependencies: Object.fromEntries(await Promise.all(nativeDependencies.map(async ([name, path]) => [name, await hash(path)]))),
};
await Bun.write(output + ".provenance.json", JSON.stringify(provenance, null, 2) + "\n");
console.log(JSON.stringify(provenance, null, 2));
