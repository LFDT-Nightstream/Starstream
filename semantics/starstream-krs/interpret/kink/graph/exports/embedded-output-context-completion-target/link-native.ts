import assert from "node:assert/strict";
import { mkdir, readlink, realpath } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";
import { nativeSource, oraclePath, pin, pinnedFile, provenance, repository, runtimeCommon, sha256 } from "./provenance";

const [archiveArgument, receiptInput, outputDirectory] = Bun.argv.slice(2);
assert.ok(archiveArgument && receiptInput && outputDirectory && Bun.argv.length === 5,
  "Usage: bun link-native.ts <prepared pinned archive> <Cargo artifacts JSONL> <output directory>");
const archive = await realpath(archiveArgument);
const receipt = resolve(receiptInput);
const directory = resolve(outputDirectory);
await mkdir(directory, { recursive: true });
const executable = oraclePath(directory);

const crates = ["starstream-compiler", "starstream-runtime", "starstream-to-wasm", "starstream-types", "starstream-wasm-opt"];
const frozen = Bun.spawnSync(["git", "-C", repository, "ls-tree", "-rz", pin, "--", ...crates, "rust-toolchain.toml"]);
assert.equal(frozen.exitCode, 0, frozen.stderr.toString());
const entries = frozen.stdout.toString().split("\0").filter(Boolean);
assert.ok(crates.every(crate => entries.some(entry => entry.split("\t")[1]?.startsWith(crate + "/"))));
for (const entry of entries) {
  const [metadata, path] = entry.split("\t");
  const [mode, kind, expected] = metadata!.split(" ");
  assert.equal(kind, "blob");
  const file = join(archive, path!);
  const bytes = mode === "120000" ? Buffer.from(await readlink(file)) : await Bun.file(file).bytes();
  const sha = new Bun.CryptoHasher("sha1").update(`blob ${bytes.length}\0`).update(bytes).digest("hex");
  assert.equal(sha, expected, path);
}
const common = join(archive, runtimeCommon);
assert.deepEqual(Buffer.from(await Bun.file(common).bytes()), pinnedFile(runtimeCommon));

type Lock = { package: { name: string; version: string; source?: string; checksum?: string }[] };
const frozenLock = Bun.TOML.parse(pinnedFile("Cargo.lock").toString()) as Lock;
const preparedLock = Bun.TOML.parse(await Bun.file(join(archive, "Cargo.lock")).text()) as Lock;
const identity = ({ name, version, source, checksum }: Lock["package"][number]) => JSON.stringify([name, version, source, checksum]);
const pinnedPackages = new Set(frozenLock.package.map(identity));
assert.ok(preparedLock.package.every(pkg => pinnedPackages.has(identity(pkg))));

type Artifact = { reason: string; target?: { name: string }; manifest_path: string; filenames: string[] };
const artifacts = (await Bun.file(receipt).text()).trim().split("\n").map(line => JSON.parse(line) as Artifact);
const names = ["serde_json", "sha2", "starstream_compiler", "starstream_runtime", "starstream_to_wasm", "starstream_types", "tokio", "tracing", "wasmtime"];
const libraries = names.map(name => {
  const rows = artifacts.filter(row => row.reason === "compiler-artifact" && row.target?.name === name);
  if (name.startsWith("starstream_")) {
    assert.ok(rows.every(row => row.manifest_path === join(archive, name.replaceAll("_", "-"), "Cargo.toml")), name);
  }
  const files = [...new Set(rows.flatMap(row => row.filenames).filter(file => file.endsWith(".rlib")))];
  assert.equal(files.length, 1, name);
  return [name, files[0]!] as const;
});
const search = [...new Set(libraries.map(([, path]) => dirname(path)))];
const result = Bun.spawnSync(["rustc", "--edition=2024", "-C", "debuginfo=0", nativeSource,
  ...search.flatMap(path => ["-L", `dependency=${path}`]),
  ...libraries.flatMap(([name, path]) => ["--extern", `${name}=${path}`]),
  "-o", executable], {
  cwd: archive, env: { ...Bun.env, STARSTREAM_PINNED_RUNTIME_COMMON: common },
  stdout: "inherit", stderr: "inherit",
});
assert.equal(result.exitCode, 0, "Pinned embedded output observer link failed");
await Bun.write(executable + ".provenance.json", JSON.stringify({
  ...await provenance(directory), verified_native_files: entries.length,
  runtime_common_sha256: await sha256(common), cargo_artifact_receipt_sha256: await sha256(receipt),
}, null, 2) + "\n");
