import { ok, strictEqual } from "node:assert/strict";
import { createHash } from "node:crypto";
import { mkdir, copyFile, realpath } from "node:fs/promises";
import { join, resolve } from "node:path";

const requested = Bun.argv[2];
ok(requested, "Provide an archive of the pinned Starstream source");
const archive = await realpath(requested);
const repository = Bun.env.STARSTREAM_SOURCE_REPOSITORY ?? resolve(import.meta.dir, "../../../..");
const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
const generated = join(import.meta.dir, "generated");
const project = join(generated, "native");
const target = Bun.env.CARGO_TARGET_DIR ? resolve(Bun.env.CARGO_TARGET_DIR) : join(archive, "target");
const executable = "starstream-pinned-publication-oracle";
function git(...args: string[]) {
  const run = Bun.spawnSync(["git", ...args], { cwd: repository, stderr: "pipe" });
  strictEqual(run.exitCode, 0, run.stderr.toString());
  return run.stdout;
}

const files = git("ls-tree", "-rz", pin, "--", "starstream-ledger/src", "starstream-ledger/build.rs",
  "starstream-ledger/wit", "starstream-ledger/Cargo.toml", "starstream-runtime/src", "starstream-runtime/Cargo.toml",
  "starstream-types/src", "starstream-types/Cargo.toml").toString().split("\0").filter(Boolean);
for (const record of files) {
  const match = /^\d+ blob ([0-9a-f]{40})\t(.+)$/.exec(record);
  ok(match);
  const [, expected, relative] = match;
  const bytes = await Bun.file(join(archive, relative)).bytes();
  strictEqual(createHash("sha1").update(`blob ${bytes.length}\0`).update(bytes).digest("hex"), expected, relative);
}
const originalLock = git("show", `${pin}:Cargo.lock`).toString();
const manifest = await Bun.file(join(import.meta.dir, "native/Cargo.toml")).text();
const pinnedManifest = manifest
  .replace('"PINNED_LEDGER"', JSON.stringify(join(archive, "starstream-ledger")))
  .replace('"PINNED_RUNTIME"', JSON.stringify(join(archive, "starstream-runtime")));
await mkdir(join(project, "src"), { recursive: true });
await Promise.all([
  Bun.write(join(project, "Cargo.toml"), pinnedManifest),
  Bun.write(join(project, "Cargo.lock"), originalLock),
  Bun.write(join(project, "rust-toolchain.toml"), git("show", `${pin}:rust-toolchain.toml`)),
  copyFile(join(import.meta.dir, "native/main.rs"), join(project, "src/main.rs")),
  copyFile(join(import.meta.dir, "native/funding_authority.rs"), join(project, "src/funding_authority.rs")),
  copyFile(join(import.meta.dir, "native/score_outputs.rs"), join(project, "src/score_outputs.rs")),
  copyFile(join(import.meta.dir, "native/spinner_rpc.rs"), join(project, "src/spinner_rpc.rs")),
]);
const child = Bun.spawn(["cargo", "build", "--offline", "--release", "--jobs", "2", "--target-dir", target, "-p", executable], {
  cwd: project, stdout: "inherit", stderr: "inherit",
});
strictEqual(await child.exited, 0, "Pinned publication observer build failed");
type Lock = { package: { name: string; version: string; source?: string; checksum?: string }[] };
const identity = ({name, version, source, checksum}: Lock["package"][number]) => JSON.stringify([name, version, source, checksum]);
const original = new Set((Bun.TOML.parse(originalLock) as Lock).package.map(identity));
const resolved = Bun.TOML.parse(await Bun.file(join(project, "Cargo.lock")).text()) as Lock;
for (const dependency of resolved.package.filter(({ name }) => name !== executable)) {
  ok(original.has(identity(dependency)), `Dependency differs from the pinned lock: ${dependency.name}`);
}
await copyFile(join(target, "release", executable), join(generated, "observe-publication"));
console.log(`Built native publication observer at ${pin}`);
