import assert from "node:assert/strict";
import { join, resolve } from "node:path";

export const workspace = resolve(import.meta.dir, "../../..");
export const repository = resolve(workspace, "../..");
export const pin = "9a13dc8aa368549756f0fbbe559b12cc45ca9f3f";
export const nativeOracle = Bun.env.STARSTREAM_SCRIPT_VALUE_ORACLE ?? join(import.meta.dir, ".native-oracle");

export const exportsByInput = {
  add: ["add"],
  let_else: ["unwrap-or-zero"],
  option_result: ["run"],
  struct_param: ["total-value"],
  utxo_types: ["script-accepts-utxos"],
  if_abi: ["maybe-hello"],
  token_attach: ["attach-any", "move-token"],
  nested_handles: ["run"],
  utxo_result: ["open"],
  option_identity: ["compare-types"],
  result_identity: ["compare-types"],
} as const;

type InputId = keyof typeof exportsByInput;

function upstreamPath(id: InputId) {
  return `starstream-to-wasm/tests/inputs/${id}.star`;
}

function isIdentity(id: InputId): id is "option_identity" | "result_identity" {
  return id === "option_identity" || id === "result_identity";
}

export function sourcePath(id: InputId) {
  if (isIdentity(id)) return join(import.meta.dir, "controls", id + ".star");
  return id === "nested_handles" || id === "utxo_result"
    ? join(import.meta.dir, "fixtures", id + ".star")
    : join(repository, upstreamPath(id));
}

function pinnedSource(id: InputId) {
  const source = Bun.spawnSync(["git", "show", `${pin}:${upstreamPath(id)}`], { cwd: repository });
  assert.equal(source.exitCode, 0, source.stderr.toString());
  return source.stdout;
}

export async function verifySource(id: InputId, source: Buffer) {
  if (isIdentity(id)) {
    const history = await Bun.file(join(import.meta.dir, "evidence", "identity-gap.json")).json();
    assert.equal(history.native_revision, pin);
    const kind = id === "option_identity" ? "option" : "result";
    assert.equal(new Bun.CryptoHasher("sha256").update(source).digest("hex"), history.identities[kind].source_sha256);
  } else if (id === "nested_handles") {
    const original = pinnedSource("option_result").toString();
    const derived = original.replace("x: Option<i64>,", "x: Option<Utxo>,")
      .replace("y: Result<i64, bool>", "y: Result<i64, Token>");
    assert.notEqual(derived, original);
    assert.deepEqual(source, Buffer.from(derived), id);
  } else if (id !== "utxo_result") {
    assert.deepEqual(source, pinnedSource(id), id);
  }
}
