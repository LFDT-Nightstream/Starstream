import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { chmod, mkdir, mkdtemp, readlink, realpath, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { reference } from "./reference";

const [input, destination] = Bun.argv.slice(2);
assert.ok(input && destination, "Usage: bun build-native.ts <prepared pinned archive> <output executable>");
const archive = await realpath(input);
const repository = resolve(import.meta.dir, "../../../../../..");
const crates = ["starstream-interpreter", "starstream-types"];
const tree = Bun.spawnSync(["git", "-C", repository, "ls-tree", "-rz", reference, "--", ...crates]);
assert.equal(tree.exitCode, 0, tree.stderr.toString());
const entries = tree.stdout.toString().split("\0").filter(Boolean);
assert.ok(crates.every(crate => entries.some(entry => entry.split("\t")[1]?.startsWith(crate + "/"))));
for (const entry of entries) {
  const [metadata, path] = entry.split("\t");
  const [mode, kind, expected] = metadata.split(" ");
  assert.equal(kind, "blob", path);
  const file = join(archive, path);
  const bytes = mode === "120000" ? Buffer.from(await readlink(file)) : await Bun.file(file).bytes();
  const actual = createHash("sha1").update(`blob ${bytes.length}\0`).update(bytes).digest("hex");
  assert.equal(actual, expected, path);
}

const temporary = await mkdtemp(join(tmpdir(), "starstream-tree-walker-build-"));
try {
  const original = join(import.meta.dir, "../native-oracle");
  const target = resolve(Bun.env.CARGO_TARGET_DIR ?? join(archive, "target"));
  const manifest = (await Bun.file(join(original, "Cargo.toml")).text())
    .replaceAll(/path = "\.\.\/\.\.\/\.\.\/\.\.\/\.\.\/\.\.\/(starstream-[a-z]+)"/g,
      (_, crate) => `path = ${JSON.stringify(join(archive, crate))}`);
  await mkdir(join(temporary, "src"));
  await Bun.write(join(temporary, "Cargo.toml"), manifest);
  await Bun.write(join(temporary, "Cargo.lock"), Bun.file(join(original, "Cargo.lock")));
  await Bun.write(join(temporary, "src/main.rs"), Bun.file(join(original, "src/main.rs")));
  const build = Bun.spawnSync(["cargo", "build", "--offline", "--locked", "--jobs", "2", "--features", "bitwise",
    "--manifest-path", join(temporary, "Cargo.toml"), "--target-dir", target], {
    cwd: archive, stdout: "inherit", stderr: "inherit",
    env: { ...Bun.env, STARSTREAM_NATIVE_INTERPRETER_REVISION: reference },
  });
  assert.equal(build.exitCode, 0);
  const output = resolve(destination);
  const binary = Bun.file(join(target, "debug/starstream-native-interpreter-oracle"));
  await Bun.write(output, binary);
  await chmod(output, 0o755);
  console.log(`Built tree-walker observer from ${entries.length} verified source files at ${reference}`);
} finally {
  await rm(temporary, { recursive: true, force: true });
}
