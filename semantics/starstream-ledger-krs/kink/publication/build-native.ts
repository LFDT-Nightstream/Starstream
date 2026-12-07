import { ok, strictEqual } from "node:assert/strict";
import { mkdir, copyFile } from "node:fs/promises";
import { join, resolve } from "node:path";
import { checkout, nativeSource } from "../../../starstream-krs/native-revision";

const revision = checkout;
const repository = Bun.env.STARSTREAM_SOURCE_REPOSITORY ?? resolve(import.meta.dir, "../../../..");
const generated = join(import.meta.dir, "generated");
const project = join(generated, "native");
const target = Bun.env.CARGO_TARGET_DIR ? resolve(Bun.env.CARGO_TARGET_DIR) : join(repository, "target");
const executable = "starstream-native-publication-oracle";

const originalLock = nativeSource(repository, revision, "Cargo.lock").toString();
const manifest = await Bun.file(join(import.meta.dir, "native/Cargo.toml")).text();
const checkoutManifest = manifest
  .replace('"LEDGER"', JSON.stringify(join(repository, "starstream-ledger")))
  .replace('"RUNTIME"', JSON.stringify(join(repository, "starstream-runtime")));
await mkdir(join(project, "src"), { recursive: true });
await Promise.all([
  Bun.write(join(project, "Cargo.toml"), checkoutManifest),
  Bun.write(join(project, "Cargo.lock"), originalLock),
  Bun.write(join(project, "rust-toolchain.toml"), nativeSource(repository, revision, "rust-toolchain.toml")),
  copyFile(join(import.meta.dir, "native/main.rs"), join(project, "src/main.rs")),
  copyFile(join(import.meta.dir, "native/funding_authority.rs"), join(project, "src/funding_authority.rs")),
  copyFile(join(import.meta.dir, "native/score_outputs.rs"), join(project, "src/score_outputs.rs")),
  copyFile(join(import.meta.dir, "native/spinner_rpc.rs"), join(project, "src/spinner_rpc.rs")),
]);
const child = Bun.spawn(["cargo", "build", "--offline", "--release", "--jobs", "2", "--target-dir", target, "-p", executable], {
  cwd: project, stdout: "inherit", stderr: "inherit",
});
strictEqual(await child.exited, 0, "Native publication observer build failed");
type Lock = { package: { name: string; version: string; source?: string; checksum?: string }[] };
const identity = ({name, version, source, checksum}: Lock["package"][number]) => JSON.stringify([name, version, source, checksum]);
const original = new Set((Bun.TOML.parse(originalLock) as Lock).package.map(identity));
const resolved = Bun.TOML.parse(await Bun.file(join(project, "Cargo.lock")).text()) as Lock;
for (const dependency of resolved.package.filter(({ name }) => name !== executable)) {
  ok(original.has(identity(dependency)), `Dependency differs from the checkout's lock: ${dependency.name}`);
}
await copyFile(join(target, "release", executable), join(generated, "observe-publication"));
console.log("Built native publication observer from the checkout");
