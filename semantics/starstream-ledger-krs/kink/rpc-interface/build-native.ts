import assert from "node:assert/strict";
import { copyFile, mkdir, realpath } from "node:fs/promises";
import { join, resolve } from "node:path";
import { checkedMethods, generated, selectors, sha256, target, type Capture, type NativeObservation } from "./native-fixtures";

const reference = Bun.argv[2];
assert.ok(reference, "Provide the prepared archive of the pinned Starstream revision");
const archive = await realpath(reference);
const repository = resolve(import.meta.dir, "../../../..");
const native = join(generated, "native");
await Promise.all([mkdir(join(native, "src/server"), { recursive: true }), mkdir(join(native, "wit"), { recursive: true })]);

function pinnedSource(path: string): Uint8Array {
  const result = Bun.spawnSync(["git", "-C", repository, "show", `${target}:${path}`]);
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return result.stdout;
}

const nativeLock = await Bun.file(join(import.meta.dir, "native/Cargo.lock")).text();
type LockEntry = { name: string; version: string; source?: string; checksum?: string };
const targetLock = Bun.TOML.parse(Buffer.from(pinnedSource("Cargo.lock")).toString()) as { package: LockEntry[] };
const oracleLock = Bun.TOML.parse(nativeLock) as { package: LockEntry[] };
for (const dependency of oracleLock.package.filter(({ source }) => source)) {
  assert.ok(targetLock.package.some(({ name, version, source, checksum }) =>
    name === dependency.name && version === dependency.version && source === dependency.source &&
    checksum === dependency.checksum), `Oracle dependency is not pinned in Starstream: ${dependency.name} ${dependency.version}`);
}

await Promise.all([
  Bun.write(join(native, "Cargo.toml"), Bun.file(join(import.meta.dir, "native/Cargo.toml"))),
  Bun.write(join(native, "Cargo.lock"), nativeLock),
  Bun.write(join(native, "src/main.rs"), Bun.file(join(import.meta.dir, "native/main.rs"))),
  Bun.write(join(native, "build.rs"), pinnedSource("starstream-ledger/build.rs")),
  Bun.write(join(native, "src/server/wit.rs"), pinnedSource("starstream-ledger/src/server/wit.rs")),
  Bun.write(join(native, "wit/ledger.wit"), pinnedSource("starstream-ledger/wit/ledger.wit")),
]);

const cargo = Bun.spawnSync(["cargo", "build", "--offline", "--locked", "--jobs", "2", "--message-format=json", "--manifest-path", join(native, "Cargo.toml")], {
  cwd: archive, env: { ...Bun.env, CARGO_TARGET_DIR: join(archive, "target") }, stderr: "inherit",
});
assert.equal(cargo.exitCode, 0, "Pinned ledger policy build failed");
type CargoArtifact = { reason: string; target?: { name: string }; executable?: string };
const artifacts = cargo.stdout.toString().trim().split("\n").map((line) => JSON.parse(line) as CargoArtifact);
const executable = artifacts.find(({ reason, target, executable }) =>
  reason === "compiler-artifact" && target?.name === "starstream-rpc-interface-oracle" && executable)?.executable;
assert.ok(executable, "Cargo did not produce the native ledger policy observer");
const policy = join(generated, "observe-policy");
await copyFile(executable, policy);

const compiler = join(generated, "pinned-compile");
const buildCompiler = Bun.spawnSync(["bun", join(checkedMethods, "build-native.ts"), archive], {
  env: { ...Bun.env, STARSTREAM_PINNED_COMPONENT_ORACLE: compiler },
  stdout: "inherit", stderr: "inherit",
});
assert.equal(buildCompiler.exitCode, 0, "Pinned Starstream compiler build failed");

const tests = Buffer.from(pinnedSource("starstream-ledger/tests/ledger.rs")).toString();
for (const selector of selectors) {
  const start = tests.indexOf(`async fn ${selector}()`);
  assert.ok(start >= 0, `Missing pinned test ${selector}`);
  const test = tests.slice(start).split("#[tokio::test]", 1)[0];
  const source = /compile_contract\(\s*r#"([\s\S]*?)"#,/.exec(test)?.[1];
  assert.ok(source, `Missing exact contract source for ${selector}`);
  const fixture = join(checkedMethods, `${selector}.star`);
  const fixtureSource = await Bun.file(fixture).bytes();
  assert.deepEqual(Buffer.from(fixtureSource), Buffer.from(source));
  const compiled = Bun.spawnSync([compiler, fixture]);
  assert.equal(compiled.exitCode, 0, compiled.stderr.toString());
  const stem = join(generated, selector);
  const component = `${stem}.component.wasm`;
  await Bun.write(component, compiled.stdout);

  const encodedWit = `${stem}.rpc-type.wasm`;
  const observed = Bun.spawnSync([policy, component, encodedWit]);
  assert.equal(observed.exitCode, 0, observed.stderr.toString());
  const result = JSON.parse(observed.stdout.toString()) as NativeObservation;
  if (selector === "rpc_get_utxo_wit") {
    const expectation = /str::from_utf8\(&wit\)\.unwrap\(\),\s*r#"([\s\S]*?)"#/.exec(test)?.[1];
    assert.ok(expectation);
    assert.equal(result.outcome, "derived");
    assert.equal(result.wit, expectation);
  } else {
    const expectation = /err\.to_string\(\),\s*"([^"]+)"/.exec(test)?.[1];
    assert.ok(expectation);
    assert.equal(result.outcome, "rejected");
    // Match the publication wrapper around the cause observed in the pure policy.
    assert.equal(`failed to build contract WIT: ${result.native_error}`, expectation);
  }
  const capture: Capture = {
    selector, target, source_sha256: sha256(fixtureSource), component_sha256: sha256(compiled.stdout), ...result,
  };
  await Bun.write(`${stem}.native.json`, JSON.stringify(capture, null, 2) + "\n");
  console.log(`${selector}: ${result.outcome} with component SHA-256 ${capture.component_sha256}`);
}
