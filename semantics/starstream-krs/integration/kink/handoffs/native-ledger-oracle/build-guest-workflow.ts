import assert from "node:assert/strict";
import { mkdir, mkdtemp, readlink, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { stringify } from "smol-toml";
import { readToml } from "../../../../kink-evidence";
import { pinnedRevision, repository } from "../../score-runtime/fixture";

const pin = await pinnedRevision();
const baseOracle = import.meta.dir;
const baseName = "starstream-ledger-handoff-oracle";
const workflow = Bun.argv[2];
assert.ok(workflow === "score" || workflow === "authorization" || workflow === "external-score" || workflow === "coordination",
  "Expected score, authorization, external-score, or coordination");
const name = `starstream-pinned-ledger-${workflow}-oracle`;
const harness = "starstream-runtime/tests/common/mod.rs";
const target = Bun.env.CARGO_TARGET_DIR ? resolve(Bun.env.CARGO_TARGET_DIR) : join(baseOracle, "target");
const workflowDependencies = workflow === "external-score"
  ? { tracing: "0.1", wasmprinter: "=0.263.0", wat: "=1.263.0" }
  : { tracing: "0.1" };
type LockedPackage = { name: string; version: string; source?: string; checksum?: string; dependencies?: string[] };
type Lock = { package: LockedPackage[] };
const identity = ({ name, version, source, checksum }: LockedPackage) => JSON.stringify([name, version, source, checksum]);
const sourcePaths = ["starstream-ledger", "starstream-compiler", "starstream-types", "starstream-to-wasm",
  "starstream-runtime", "starstream-wasm-opt", "starstream-interleaving-spec", "starstream-interleaving-prover",
  "starstream-proving-runtime", "docs/errors", "docs/warnings", "examples/score.star", "rust-toolchain.toml"];

async function run(command: string[], cwd: string) {
  const child = Bun.spawn(command, { cwd, stdout: "inherit", stderr: "inherit" });
  assert.equal(await child.exited, 0, `${command[0]} failed for the pinned ${workflow} observer`);
}

const scratch = await mkdtemp(join(tmpdir(), `starstream-ledger-${workflow}-native-`));
try {
  const archive = Bun.env.STARSTREAM_PINNED_REPO;
  const pinned = archive ? resolve(archive) : join(scratch, "starstream");
  if (!archive) {
    await mkdir(pinned);
    const source = join(scratch, "source.tar");
    await run(["git", "archive", "--output", source, pin], repository);
    await run(["tar", "-xf", source], pinned);
  }
  const files = Bun.spawnSync(["git", "ls-tree", "-rz", pin, "--", ...sourcePaths], { cwd: repository });
  assert.equal(files.exitCode, 0, files.stderr.toString());
  const entries = files.stdout.toString().split("\0").filter(Boolean);
  assert.ok(entries.length > 0, "Expected pinned source entries");
  for (const entry of entries) {
    const [metadata, path] = entry.split("\t");
    const [mode, kind, hash] = metadata.split(" ");
    assert.equal(kind, "blob", path);
    const contents = mode === "120000" ? Buffer.from(await readlink(join(pinned, path)))
      : await Bun.file(join(pinned, path)).bytes();
    const actual = new Bun.CryptoHasher("sha1").update(`blob ${contents.length}\0`).update(contents).digest("hex");
    assert.equal(actual, hash, `Archive differs from ${pin} for ${path}`);
  }
  const manifest = (await Bun.file(join(baseOracle, "Cargo.toml")).text())
    .replace(`name = "${baseName}"`, `name = "${name}"`)
    .replace("[dependencies]\n", "[dependencies]\n" + stringify(workflowDependencies))
    .replace(/path = "(?:\.\.\/)+([^"]+)"/g, (_entry, crate) => `path = ${JSON.stringify(join(pinned, crate))}`);
  const lock = await readToml<Lock>(join(baseOracle, "Cargo.lock"));
  const tool = lock.package.find((item) => item.name === baseName);
  assert.ok(tool?.dependencies);
  tool.name = name;
  tool.dependencies = [...tool.dependencies, ...Object.keys(workflowDependencies)].sort();
  if (workflow === "external-score") {
    const pinnedLock = await readToml<typeof lock>(join(pinned, "Cargo.lock"));
    for (const dependency of ["wast", "wat"]) {
      const record = pinnedLock.package.find(({ name }) => name === dependency);
      assert.ok(record, `Expected pinned ${dependency} package`);
      lock.package.push(record);
    }
  }
  const main = (await Bun.file(join(import.meta.dir, `../../ledger-${workflow}/native.rs`)).text())
    .replace(`"/PINNED/${harness}"`, JSON.stringify(join(pinned, harness)));
  await mkdir(join(scratch, "src"));
  await Promise.all([
    Bun.write(join(scratch, "Cargo.toml"), manifest),
    Bun.write(join(scratch, "Cargo.lock"), stringify(lock)),
    Bun.write(join(scratch, "rust-toolchain.toml"), Bun.file(join(pinned, "rust-toolchain.toml"))),
    Bun.write(join(scratch, "src/main.rs"), main),
  ]);
  if (workflow === "external-score") {
    const expected = new Set(lock.package.map(identity));
    const resolve = Bun.spawnSync(["cargo", "metadata", "--offline", "--format-version", "1"], {
      cwd: scratch, stdout: "ignore", stderr: "pipe",
    });
    assert.equal(resolve.exitCode, 0, resolve.stderr.toString());
    for (const dependency of (await readToml<Lock>(join(scratch, "Cargo.lock"))).package) {
      assert.ok(expected.has(identity(dependency)), `Unexpected locked dependency ${dependency.name} ${dependency.version}`);
    }
  }
  await run(["cargo", "build", "--offline", "--locked", "--jobs", "2", "--target-dir", target], scratch);
  console.log(join(target, "debug", name));
} finally {
  await rm(scratch, { recursive: true, force: true });
}
