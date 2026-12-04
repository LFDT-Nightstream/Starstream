import assert from "node:assert/strict";
import { readlink, realpath } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";
import { defaultOracle, nativeSource, observerIdentity, pin, pinnedFile, repository, sha256 } from "./native-reference";

const [archiveInput, artifactPath, outputInput = defaultOracle, sourceInput = nativeSource, decoder] = Bun.argv.slice(2);
assert.ok(archiveInput && artifactPath && Bun.argv.length <= 7
  && (decoder === undefined || decoder === "--with-wit-decoder"),
  "Usage: bun link-native.ts <prepared pinned archive> <Cargo artifacts JSONL> [output executable] [observer source] [--with-wit-decoder]");
const archive = await realpath(archiveInput);
const output = resolve(outputInput);
const source = resolve(sourceInput);
const crates = ["starstream-runtime", "starstream-compiler", "starstream-types", "starstream-to-wasm", "starstream-wasm-opt"];
const tree = Bun.spawnSync(["git", "-C", repository, "ls-tree", "-rz", pin, "--", ...crates, "rust-toolchain.toml"]);
assert.equal(tree.exitCode, 0, tree.stderr.toString());
const entries = tree.stdout.toString().split("\0").filter(Boolean);
assert.ok(crates.every(crate => entries.some(entry => entry.split("\t")[1]?.startsWith(crate + "/"))));
for (const entry of entries) {
  const [metadata, path] = entry.split("\t");
  const [mode, kind, expected] = metadata.split(" ");
  assert.equal(kind, "blob", path);
  const file = join(archive, path);
  const bytes = mode === "120000" ? Buffer.from(await readlink(file)) : await Bun.file(file).bytes();
  const sha = new Bun.CryptoHasher("sha1").update(`blob ${bytes.length}\0`).update(bytes).digest("hex");
  assert.equal(sha, expected, path);
}

type Dependency = { name: string; version: string; source?: string; checksum?: string };
type Lock = { package: Dependency[] };
const identity = ({ name, version, source, checksum }: Dependency) => JSON.stringify([name, version, source, checksum]);
const frozenLock = Bun.TOML.parse(pinnedFile("Cargo.lock").toString()) as Lock;
const preparedLock = Bun.TOML.parse(await Bun.file(join(archive, "Cargo.lock")).text()) as Lock;
const identities = new Set(frozenLock.package.map(identity));
assert.ok(preparedLock.package.every(pkg => identities.has(identity(pkg))), "Prepared Cargo package identity changed");

type Artifact = { package_id: string; features: string[]; reason: string; target?: { name: string }; manifest_path: string; filenames: string[] };
const artifacts = (await Bun.file(artifactPath).text()).trim().split("\n").map(line => JSON.parse(line) as Artifact);
const libraryNames = ["serde_json", "starstream_compiler", "starstream_runtime", "starstream_to_wasm", "starstream_types", "wasmtime"];
if (decoder) libraryNames.push("wit_component");
const libraries = libraryNames.map(name => {
  const candidates = artifacts.filter(row => row.reason === "compiler-artifact" && row.target?.name === name);
  if (name === "wit_component") {
    const { workspace: { dependencies } } = Bun.TOML.parse(pinnedFile("Cargo.toml").toString()) as {
      workspace: { dependencies: { "wit-component": string } };
    };
    const expected = frozenLock.package.find(pkg => pkg.name === "wit-component" && pkg.version === dependencies["wit-component"]);
    assert.ok(expected?.source, "Missing the native wrapper's WIT decoder in the pinned Cargo lock");
    const packageId = expected.source + "#wit-component@" + expected.version;
    const matched = candidates.filter(row => row.package_id === packageId);
    // Cargo can report both host and target copies of the same decoder.
    const features = new Set(matched.map(row => JSON.stringify(row.features)));
    assert.equal(features.size, 1, "Expected a common feature set for the pinned WIT decoder");
    const files = matched.flatMap(row => row.filenames).filter(path => path.endsWith(".rlib"));
    assert.ok(files.length > 0, "Missing pinned WIT decoder library");
    return [name, files.at(-1)!] as const;
  }
  if (name.startsWith("starstream_")) {
    assert.ok(candidates.every(row => row.manifest_path === join(archive, name.replaceAll("_", "-"), "Cargo.toml")),
      "Unexpected Cargo source for " + name);
  }
  const files = new Set(candidates.flatMap(row => row.filenames).filter(path => path.endsWith(".rlib")));
  assert.equal(files.size, 1, "Expected one Cargo library for " + name);
  return [name, [...files][0]!] as const;
});

const lookup = [...new Set(libraries.map(([, path]) => dirname(path)))];
const linked = Bun.spawnSync(["rustc", "--edition=2024", "-C", "debuginfo=0", source,
  ...lookup.flatMap(path => ["-L", `dependency=${path}`]),
  ...libraries.flatMap(([name, path]) => ["--extern", `${name}=${path}`]),
  "-o", output], { cwd: archive, stdout: "inherit", stderr: "inherit" });
assert.equal(linked.exitCode, 0, "Pinned component observer link failed");
await Bun.write(output + ".provenance.json", JSON.stringify({
  ...await observerIdentity(output, source),
  verified_native_files: entries.length,
  cargo_artifact_receipt_sha256: await sha256(artifactPath),
}, null, 2) + "\n");
console.log(`Built the component observer from ${entries.length} verified source entries at ${pin}`);
