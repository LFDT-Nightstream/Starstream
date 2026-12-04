import assert from "node:assert/strict";
import { mkdtemp, readdir, realpath, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { basename, join, resolve } from "node:path";
import { frozenObserverSource } from "../../../../kink-evidence";
import { nativePin } from "../native";

const [input, output, mode, ...extra] = Bun.argv.slice(2);
assert.ok(input && output && !extra.length && (mode === undefined || mode === "--utxo-driver"),
  "Usage from the repository root: bun build.ts <pinned census archive> <output executable> [--utxo-driver]");
const archive = resolve(input);
const oracle = resolve(output);
const roots = ["starstream-compiler", "starstream-types", "starstream-to-wasm", "starstream-wasm-opt", "starstream-runtime"]
  .flatMap(crate => [crate + "/src", crate + "/Cargo.toml"]);
roots.push("starstream-to-wasm/wit", "docs/errors", "docs/warnings", "rust-toolchain.toml");

function git(...args: string[]) {
  const result = Bun.spawnSync(["git", ...args]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return result.stdout.toString();
}

const files = git("ls-tree", "-r", "-z", nativePin, "--", ...roots).split("\0").filter(Boolean);
for (const file of files) {
  const [metadata, name] = file.split("\t");
  const [, kind, expected] = metadata.split(" ");
  assert.equal(kind, "blob", name);
  const bytes = await Bun.file(join(archive, name)).bytes();
  const actual = new Bun.CryptoHasher("sha1").update(`blob ${bytes.length}\0`).update(bytes).digest("hex");
  assert.equal(actual, expected, name);
}

type Package = { name: string; version: string; source?: string; checksum?: string };
type Lock = { package: Package[] };
const identity = ({ name, version, source, checksum }: Package) => JSON.stringify([name, version, source, checksum]);
const original = Bun.TOML.parse(git("show", `${nativePin}:Cargo.lock`)) as Lock;
const retained = Bun.TOML.parse(await Bun.file(join(archive, "Cargo.lock")).text()) as Lock;
const identities = new Set(original.package.map(identity));
for (const pack of retained.package) assert.ok(identities.has(identity(pack)), `dependency differs from pin: ${pack.name}`);

const log = await Bun.file(join(archive, "wasm-runtime.log")).text();
const testRun = log.match(/Running tests\/multifile\.rs \(([^)]+)\)/);
assert.ok(testRun, "No completed pinned census artifact for the multifile test");
const target = await realpath(join(archive, "target", "debug"));
const deps = join(target, "deps");
const fingerprints = join(target, ".fingerprint");
const test = basename(testRun[1]);
assert.ok(await Bun.file(join(deps, test)).exists(), test);
const fingerprint = join(fingerprints, "starstream-to-wasm-" + test.slice("multifile-".length), "test-integration-test-multifile.json");

type Dependency = [bigint, string, boolean, bigint];
async function dependencies(file: string): Promise<Dependency[]> {
  // Cargo fingerprints contain integer identities wider than JavaScript's exact Number range.
  return JSON.parse(await Bun.file(file).text(), (_key, value, context) =>
    typeof value === "number" && /^\d+$/.test(context.source) ? BigInt(context.source) : value).deps;
}

const index = new Map<string, string[]>();
const directoryFiles = await Promise.all((await readdir(fingerprints)).map(async directory =>
  [directory, await readdir(join(fingerprints, directory))] as const));
for (const [directory, entries] of directoryFiles) {
  for (const entry of entries.filter(file => /^lib-[a-zA-Z0-9_]+$/.test(file))) {
    const name = entry.slice(4);
    const paths = index.get(name) ?? [];
    paths.push(join(fingerprints, directory, entry));
    index.set(name, paths);
  }
}

const libraries = new Set(["starstream_compiler", "starstream_types", "starstream_runtime", "starstream_to_wasm",
  "wasmtime", "tokio", "sha2", "tracing", "serde_json", "serde"]);
const pending = await dependencies(fingerprint);
const visited = new Set<string>();
const linked = new Map<string, string>();
while (pending.length && linked.size < libraries.size) {
  const [, name, , identity] = pending.shift()!;
  const bytes = Buffer.alloc(8);
  bytes.writeBigUInt64LE(identity);
  const expected = bytes.toString("hex");
  const key = name + ":" + expected;
  if (visited.has(key)) continue;
  visited.add(key);
  const candidates = await Promise.all((index.get(name) ?? []).map(async file =>
    (await Bun.file(file).text()).trim() === expected ? file : undefined));
  const matches = candidates.filter(file => file !== undefined);
  if (matches.length === 0) continue;
  assert.equal(matches.length, 1, key);
  const [file] = matches;
  if (libraries.has(name)) {
    const suffix = file.split("/").at(-2)!.split("-").at(-1);
    const library = join(deps, `lib${name}-${suffix}.rlib`);
    assert.ok(await Bun.file(library).exists(), library);
    assert.ok(!linked.has(name) || linked.get(name) === library, name);
    linked.set(name, library);
  }
  pending.push(...await dependencies(file + ".json"));
}
assert.deepEqual([...linked.keys()].sort(), [...libraries].sort(), "missing warmed pinned census libraries");

const toolchain = (await Bun.file(join(archive, "rust-toolchain.toml")).text()).match(/^channel\s*=\s*"([^"]+)"/m)?.[1];
assert.ok(toolchain, "missing pinned Rust toolchain");
const scratch = await mkdtemp(join(tmpdir(), "starstream-pinned-graph-observer-"));
let driverSources;
try {
  let source = join(scratch, "observe.rs");
  if (mode === "--utxo-driver") {
    const { prepareUtxoDriver } = await import("../../pinned-utxo-runtime/prepare-driver");
    const driver = await prepareUtxoDriver(archive, scratch);
    source = driver.entry;
    driverSources = driver.sources;
  } else {
    await Promise.all([
      Bun.write(source, Bun.file(join(import.meta.dir, "observe.rs"))),
      Bun.write(join(scratch, "runtime_fixture.rs"), frozenObserverSource(
        "semantics/starstream-krs/integration/src/bin/starstream-native-oracle/runtime_fixture.rs",
        "bbb785f3c1a1265e4becf314d54ced0400524d6d0875f08a10f2c36e3a8c0745",
      )),
    ]);
  }
  const arguments_ = [...linked].flatMap(([name, file]) => [
    "--extern", `${mode === "--utxo-driver" && name === "starstream_to_wasm" ? "pinned_codegen" : name}=${file}`,
  ]);
  const command = ["rustup", "run", toolchain, "rustc", "--edition", "2024", "-L", "dependency=" + deps,
    ...arguments_, source, "-o", oracle];
  const child = Bun.spawn(command, { stdout: "inherit", stderr: "inherit" });
  assert.equal(await child.exited, 0, "pinned observer link");
} finally {
  await rm(scratch, { recursive: true, force: true });
}
const digest = new Bun.CryptoHasher("sha256").update(await Bun.file(oracle).arrayBuffer()).digest("hex");
await Bun.write(oracle + ".provenance.json", JSON.stringify({
  native_pin: nativePin,
  oracle_sha256: digest,
  source_blobs_verified: files.length,
  lock_identities_verified: retained.package.length,
  census_fingerprint: fingerprint,
  libraries: Object.fromEntries(linked),
  ...(driverSources ? { utxo_driver_sources: driverSources } : {}),
}, null, 2) + "\n");
