import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { copyFile, mkdtemp, readlink, realpath, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { repository } from "../fixture";
import { defaultOracle, nativeSource, pin, provenance } from "./provenance";

type CargoArtifact = { reason: string; target?: { name: string }; features?: string[]; filenames?: string[] };
const [input, destination = defaultOracle] = Bun.argv.slice(2);
assert.ok(input && Bun.argv.length <= 4, "Usage: bun build-native.ts <prepared pinned archive> [output executable]");
const archive = await realpath(input);
const crates = ["starstream-runtime", "starstream-compiler", "starstream-types", "starstream-to-wasm", "starstream-wasm-opt"];
const tree = Bun.spawnSync(["git", "-C", repository, "ls-tree", "-rz", pin, "--", ...crates]);
assert.equal(tree.exitCode, 0, tree.stderr.toString());
const entries = tree.stdout.toString().split("\0").filter(Boolean);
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

const cargo = Bun.spawnSync(["cargo", "test", "--offline", "--locked", "--jobs", "2", "--no-run",
  "-p", "starstream-to-wasm", "--test", "bitwise", "--message-format=json"], {
  cwd: archive, stderr: "inherit",
});
assert.equal(cargo.exitCode, 0, "Pinned native dependencies failed to build");
const artifacts = cargo.stdout.toString().trim().split("\n").map(line => JSON.parse(line) as CargoArtifact);
const libraries = ["anyhow", "miette", "serde_json", "sha2", "starstream_compiler", "starstream_runtime",
  "starstream_to_wasm", "tracing", "wasmtime"].map(crate => {
  const candidates = artifacts.filter(({ reason, target, features }) =>
    reason === "compiler-artifact" && target?.name === crate && (crate !== "anyhow" || features?.includes("std")));
  const paths = new Set(candidates.flatMap(({ filenames = [] }) => filenames).filter(path => path.endsWith(".rlib")));
  assert.equal(paths.size, 1, `Expected one pinned rlib for ${crate}`);
  return [crate, [...paths][0]] as const;
});

const temporary = await mkdtemp(join(tmpdir(), "starstream-script-signature-reference-"));
try {
  const source = join(temporary, "main.rs");
  const output = resolve(destination);
  await copyFile(nativeSource, source);
  await copyFile(join(archive, "starstream-runtime/tests/common/mod.rs"), join(temporary, "runtime_common.rs"));
  const lookup = [...new Set(libraries.map(([, path]) => dirname(path)))];
  const build = Bun.spawnSync(["rustc", "--edition=2024", source,
    ...lookup.flatMap(path => ["-L", `dependency=${path}`]),
    ...libraries.flatMap(([crate, path]) => ["--extern", `${crate}=${path}`]), "-o", output], {
    cwd: archive, stdout: "inherit", stderr: "inherit",
  });
  assert.equal(build.exitCode, 0, "Pinned runtime observer link failed");
  await Bun.write(output + ".provenance.json", JSON.stringify(await provenance(output), null, 2) + "\n");
  console.log(`Built the signature observer from ${entries.length} verified source entries at ${pin}`);
} finally {
  await rm(temporary, { recursive: true, force: true });
}
