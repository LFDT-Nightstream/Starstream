import assert from "node:assert/strict";
import { join, resolve } from "node:path";

export const packageDirectory = Bun.env.STARSTREAM_KRS_DIR
  ? resolve(Bun.env.STARSTREAM_KRS_DIR)
  : resolve(import.meta.dir, "../../..");
export const repository = resolve(packageDirectory, "../..");
export const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const sourcePath = "starstream-proving-runtime/tests/common/mod.rs";
export const entry = "multi-utxo.star";
export const action = { CallExport: { name: "example", arguments: [] } };
export const digest = "796affca441a02d76e1fa9e4262763caece5e465776853861a2776ae450b8452";
export const ledgerOracle = join(packageDirectory, "integration/kink/handoffs/native-ledger-oracle");
export const nativeName = "starstream-pinned-multi-utxo-finalize-oracle";
export const nativeTarget = Bun.env.CARGO_TARGET_DIR
  ? resolve(Bun.env.CARGO_TARGET_DIR)
  : join(ledgerOracle, "target");
export const nativeExecutable = Bun.env.STARSTREAM_MULTI_UTXO_ORACLE ?? join(nativeTarget, "debug", nativeName);

export function pinnedBlob(file: string): Buffer {
  const result = Bun.spawnSync(["git", "show", `${pin}:${file}`], { cwd: repository, stdout: "pipe", stderr: "pipe" });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return result.stdout;
}

export function source(): string {
  const literal = pinnedBlob(sourcePath).toString().match(/pub const MULTI_UTXO: &str = r#"([\s\S]+?)"#;/);
  assert.ok(literal, "Missing original MULTI_UTXO literal");
  assert.equal(new Bun.CryptoHasher("sha256").update(literal[1]).digest("hex"), digest);
  return literal[1];
}
