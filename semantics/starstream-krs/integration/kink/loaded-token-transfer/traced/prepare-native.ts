import assert from "node:assert/strict";
import { mkdir, readlink } from "node:fs/promises";
import { join, resolve } from "node:path";
import { stringify } from "smol-toml";
import { executable, pin, repository, sha256 } from "./fixture";

const [archivePath, outputPath, ...extra] = Bun.argv.slice(2);
assert.ok(archivePath && outputPath && !extra.length, "Usage: bun prepare-native.ts <pinned archive> <scratch output>");
const archive = resolve(archivePath);
const output = resolve(outputPath);
const baseName = "starstream-ledger-handoff-oracle";
const handoffRevision = "363d87bbb58fabb640dc9943ee2c2d7fcc9cd159";
const integration = "semantics/starstream-krs/integration";
const handoff = `${integration}/kink/handoffs/native-ledger-oracle`;
const dependencies = { tracing: "0.1", wasmprinter: "=0.263.0", wat: "=1.263.0" };
const paths = ["starstream-compiler", "starstream-interleaving-prover", "starstream-interleaving-spec",
  "starstream-ledger", "starstream-proving-runtime", "starstream-runtime", "starstream-to-wasm", "starstream-types",
  "starstream-wasm-opt", "docs/errors", "docs/warnings", "rust-toolchain.toml", "Cargo.lock"];
function git(...args: string[]) {
  const result = Bun.spawnSync(["git", "-C", repository, ...args]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return result.stdout;
}

const entries = git("ls-tree", "-rz", pin, "--", ...paths).toString().split("\0").filter(Boolean);
assert.ok(entries.length);
for (const entry of entries) {
  const [metadata, path] = entry.split("\t");
  const [mode, kind, expected] = metadata.split(" ");
  assert.equal(kind, "blob", path);
  const file = join(archive, path);
  const bytes = mode === "120000" ? Buffer.from(await readlink(file)) : await Bun.file(file).bytes();
  const blob = new Bun.CryptoHasher("sha1").update(`blob ${bytes.length}\0`).update(bytes).digest("hex");
  assert.equal(blob, expected, `Archive differs from ${pin} at ${path}`);
}

const manifest = git("show", `${handoffRevision}:${handoff}/Cargo.toml`).toString()
  .replace(`name = "${baseName}"`, `name = "${executable}"`)
  .replace("[dependencies]\n", "[dependencies]\n" + stringify(dependencies))
  .replace(/path = "(?:\.\.\/)+([^"]+)"/g, (_entry, crate) => `path = ${JSON.stringify(join(archive, crate))}`);
type Package = { name: string; version: string; source?: string; checksum?: string; dependencies?: string[] };
type Lock = { package: Package[] };
const lock = Bun.TOML.parse(git("show", `${handoffRevision}:${handoff}/Cargo.lock`).toString()) as Lock;
const pinLock = Bun.TOML.parse(await Bun.file(join(archive, "Cargo.lock")).text()) as Lock;
const tool = lock.package.find(({ name }) => name === baseName);
assert.ok(tool?.dependencies);
tool.name = executable;
tool.dependencies = [...tool.dependencies, ...Object.keys(dependencies)].sort();
for (const name of ["wast", "wat"]) {
  const matches = pinLock.package.filter(entry => entry.name === name);
  assert.equal(matches.length, 1, name);
  const [entry] = matches;
  if (name === "wast") {
    assert.ok(entry.dependencies?.includes("unicode-width 0.2.2"));
    entry.dependencies = entry.dependencies.map(dependency =>
      dependency === "unicode-width 0.2.2" ? "unicode-width 0.2.3" : dependency);
  }
  lock.package.push(entry);
}
const identity = ({ name, version, source, checksum }: Package) => JSON.stringify([name, version, source, checksum]);
const pinned = new Set(pinLock.package.map(identity));
const adapterOnly = lock.package.filter(entry => entry.name !== executable && !pinned.has(identity(entry)));
assert.equal(adapterOnly.length, 60, "Observer dependency context differs from the captured handoff lock");

let common = git("show", `${handoffRevision}:${integration}/src/bin/starstream-native-oracle/runtime_fixture.rs`).toString()
  .replace(/^(?:\/\/![^\n]*\n)+\n/, "");
common = common.replace("pub struct Ctx {\n",
  "pub struct Ctx {\n    pub traces: starstream_proving_runtime::WasmtimeTraceRegistry,\n") +
  "\nimpl starstream_proving_runtime::WasmTraceSink for Ctx {\n" +
  "    fn wasm_trace_registry(&self) -> &starstream_proving_runtime::WasmtimeTraceRegistry { &self.traces }\n" +
  "    fn wasm_trace_registry_mut(&mut self) -> &mut starstream_proving_runtime::WasmtimeTraceRegistry { &mut self.traces }\n}\n";
assert.equal(sha256(Buffer.from(common)), "dcfc548ca57ca062cb39aa3b4106fdcd9351ed6392f251c942ea384593f69e26");

const seed = git("show", `${handoffRevision}:${integration}/kink/loaded-token-transfer/native.rs`);
assert.equal(sha256(seed), "7f3023479d1bf2d1932eb4147b1cfa75797fb6c916663b8617f5661e62b3f9da");
await mkdir(join(output, "src"), { recursive: true });
await Promise.all([
  Bun.write(join(output, "Cargo.toml"), manifest),
  Bun.write(join(output, "Cargo.lock"), stringify(lock)),
  Bun.write(join(output, "rust-toolchain.toml"), Bun.file(join(archive, "rust-toolchain.toml"))),
  Bun.write(join(output, "src/main.rs"), Bun.file(join(import.meta.dir, "native.rs"))),
  Bun.write(join(output, "src/common.rs"), common),
  Bun.write(join(output, "src/transfer.rs"), seed),
]);
const patch = Bun.spawnSync(["patch", "-s", "-p1"], {
  cwd: output,
  stdin: Buffer.from(await Bun.file(join(import.meta.dir, "native-trace.patch")).bytes()),
});
assert.equal(patch.exitCode, 0, patch.stderr.toString());
assert.equal(sha256(await Bun.file(join(output, "src/transfer.rs")).bytes()),
  "a1cd926a2190afbb2d66853a7b8657cc7053e36d9c9426ee25348bfe8e8f64a7");
console.log(`Prepared ${executable} from ${entries.length} verified files at ${pin} with the captured handoff dependency context`);
