import assert from "node:assert/strict";
import { join, resolve } from "node:path";

export const workspace = Bun.env.STARSTREAM_KRS_DIR ? resolve(Bun.env.STARSTREAM_KRS_DIR) : resolve(import.meta.dir, "../../..");
export const repository = resolve(workspace, "../..");
export const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const selectorPath = "starstream-proving-runtime/tests/runtime_e2e.rs";
export const harnessPath = "starstream-proving-runtime/tests/common/mod.rs";
export const action = { CallExport: { name: "main", arguments: [] } };
export const reentry = {
  entry: "same-instance-effect.star",
  digest: "9727f7fb1c49c8f69e57a3c4e7de411a0c7bcf72a45172187aece55ef3978197",
  literal: "EFFECT_REENTRY",
  artifact: "checked.json",
};
export const popped = {
  entry: "popped-effect.star",
  digest: "2a26c07a653cf67db78bcaffbd49e9992f6dea1ab77bf4c739f223f1f44567ef",
  literal: "UNHANDLED_EFFECT",
  artifact: "popped-checked.json",
};
export const fixtures = [reentry, popped];
export const name = "starstream-pinned-same-instance-effect-oracle";
export const baseOracle = join(workspace, "integration/kink/handoffs/native-ledger-oracle");
export const nativeTarget = Bun.env.CARGO_TARGET_DIR ? resolve(Bun.env.CARGO_TARGET_DIR) : join(baseOracle, "target");
export const native = Bun.env.STARSTREAM_SAME_INSTANCE_EFFECT_ORACLE ?? join(nativeTarget, "debug", name);

export function blob(file: string) {
  const result = Bun.spawnSync(["git", "show", `${pin}:${file}`], { cwd: repository, stdout: "pipe", stderr: "pipe" });
  assert.equal(result.exitCode, 0, result.stderr.toString());
  return result.stdout;
}

export function source(fixture: typeof reentry) {
  const literal = blob(selectorPath).toString().match(new RegExp(`const ${fixture.literal}: &str = r#"([\\s\\S]+?)"#;`));
  assert.ok(literal, `Missing pinned ${fixture.literal} literal`);
  assert.equal(new Bun.CryptoHasher("sha256").update(literal[1]).digest("hex"), fixture.digest);
  return literal[1];
}
