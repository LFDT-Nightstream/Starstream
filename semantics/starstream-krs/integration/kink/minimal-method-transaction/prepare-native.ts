import assert from "node:assert/strict";
import { join, resolve } from "node:path";

const [archive, outputPath] = Bun.argv.slice(2);
assert.ok(archive && outputPath, "Usage: bun prepare-native.ts <pinned archive> <scratch output>");
const output = resolve(outputPath);
const prepared = Bun.spawnSync(["bun", join(import.meta.dir, "../token-replay/minted-quint/prepare-native.ts"),
  resolve(archive), output], { stdout: "inherit", stderr: "inherit" });
assert.equal(prepared.exitCode, 0);

const base = "starstream-pinned-minted-execution-oracle";
const executable = "starstream-pinned-minimal-method-quint-oracle";
for (const name of ["Cargo.toml", "Cargo.lock"]) {
  const path = join(output, name);
  const source = await Bun.file(path).text();
  assert.ok(source.includes(`name = "${base}"`));
  await Bun.write(path, source.replace(`name = "${base}"`, `name = "${executable}"`));
}
const runtime = await Bun.file(join(resolve(archive), "starstream-proving-runtime/tests/runtime_e2e.rs")).text();
const start = runtime.indexOf("fn call_other_types_method(");
const end = runtime.indexOf("\n#[tokio::test]", start);
assert.ok(start >= 0 && end > start, "Expected the pinned wrong-type method mutation");
await Bun.write(join(output, "src/wrong-type-method.rs"), runtime.slice(start, end));
await Bun.write(join(output, "src/main.rs"), Bun.file(join(import.meta.dir, "native.rs")));
