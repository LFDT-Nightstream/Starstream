import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { readlink, realpath } from "node:fs/promises";
import { dirname, join, resolve } from "node:path";

const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const repository = resolve(import.meta.dir, "../../../../../..");
type CargoArtifact = { reason: string; target?: { name: string }; filenames?: string[] };

export async function buildPinnedSnapshotObserver(reference: string | undefined, source: string, output: string,
  crates: string[], runtimeCommon = false) {
  assert.ok(reference, "Provide the prepared archive of the pinned Starstream revision");
  const archive = await realpath(reference);
  const checks = ["starstream-compiler", "starstream-to-wasm", "starstream-types", "starstream-wasm-opt"];
  if (runtimeCommon) checks.push("starstream-runtime");
  const tree = Bun.spawnSync(["git", "-C", repository, "ls-tree", "-rz", pin, "--", ...checks]);
  assert.equal(tree.exitCode, 0, tree.stderr.toString());

  const entries = tree.stdout.toString().split("\0").filter(Boolean);
  assert.ok(entries.length);
  for (const entry of entries) {
    const [metadata, path] = entry.split("\t");
    const [mode, kind, expected] = metadata.split(" ");
    assert.equal(kind, "blob", path);
    const file = join(archive, path);
    const bytes = mode === "120000" ? Buffer.from(await readlink(file)) : await Bun.file(file).bytes();
    const blob = createHash("sha1").update(`blob ${bytes.length}\0`).update(bytes).digest("hex");
    assert.equal(blob, expected, `Native source differs from the target pin at ${path}`);
  }

  const cargo = Bun.spawnSync(["cargo", "test", "--offline", "--locked", "--jobs", "2", "--no-run",
    "-p", "starstream-to-wasm", "--test", "snapshots", "--message-format=json"], {
    cwd: archive, stderr: "inherit",
  });
  assert.equal(cargo.exitCode, 0, "Pinned snapshot target failed to build");
  const artifacts = cargo.stdout.toString().trim().split("\n").map((line) => JSON.parse(line) as CargoArtifact);
  const libraries = crates.map((crate) => {
    const matches = new Set(artifacts.filter(({ reason, target }) => reason === "compiler-artifact" &&
      target?.name === crate).flatMap(({ filenames = [] }) => filenames).filter((file) => file.endsWith(".rlib")));
    assert.equal(matches.size, 1, `Expected one ${crate} library from the pinned Cargo build`);
    return { crate, library: [...matches][0] };
  });
  const lookup = [...new Set(libraries.map(({ library }) => dirname(library)))];
  const rustc = Bun.spawnSync(["rustc", "--edition=2024", source,
    ...lookup.flatMap((path) => ["-L", `dependency=${path}`]),
    ...libraries.flatMap(({ crate, library }) => ["--extern", `${crate}=${library}`]), "-o", resolve(output)], {
    cwd: archive, stdout: "inherit", stderr: "inherit",
    env: { ...Bun.env, STARSTREAM_PINNED_RUNTIME_COMMON: join(archive, "starstream-runtime/tests/common/mod.rs") },
  });
  assert.equal(rustc.exitCode, 0, "Pinned native observer build failed");
  console.log(`Built the native observer from ${entries.length} verified source entries at ${pin}`);
}
