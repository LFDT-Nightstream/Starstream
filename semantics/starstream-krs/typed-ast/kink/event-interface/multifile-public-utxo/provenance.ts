import assert from "node:assert/strict";
import { join } from "node:path";

export const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const nativeSource = join(import.meta.dir, "observe-native.rs");
export const defaultOracle = join(import.meta.dir, ".native-oracle");
export const repository = join(import.meta.dir, "../../../../../..");

export function sha256(bytes: ArrayBuffer | ArrayBufferView) {
  return new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
}

export async function provenance(oracle: string) {
  return {
    native_pin: pin,
    observer_sha256: sha256(await Bun.file(oracle).arrayBuffer()),
    source_sha256: sha256(await Bun.file(nativeSource).arrayBuffer()),
  };
}

export function verifyFixture(path: string, received: { $hex: string }) {
  const original = Bun.spawnSync(["git", "show", `${pin}:starstream-to-wasm/tests/multifile/public_utxo/${path}`],
    { cwd: repository });
  assert.equal(original.exitCode, 0, original.stderr.toString());
  assert.deepEqual(Buffer.from(received.$hex, "hex"), original.stdout, path);
}
