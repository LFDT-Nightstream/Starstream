import assert from "node:assert/strict";
import { join } from "node:path";
import { entry, sourcePath } from "./fixture";

export const harness = "starstream-runtime/tests/common/mod.rs";
export const completion = Bun.TOML.parse(
  await Bun.file(join(import.meta.dir, "completion-target.toml")).text(),
) as { starstream: string; observer: { harness_sha256: string } };

export function sha256(bytes: ArrayBuffer | ArrayBufferView) {
  return new Bun.CryptoHasher("sha256").update(bytes).digest("hex");
}

export async function observerSource() {
  const source = await Bun.file(join(import.meta.dir, "native.rs")).text();
  return source.replace(`"/PINNED/${harness}"`, '"runtime_common.rs"');
}

export async function sourceHashes() {
  return {
    "native/main.rs": sha256(Buffer.from(await observerSource())),
    "native/runtime_common.rs": completion.observer.harness_sha256,
    [entry]: sha256(await Bun.file(sourcePath).arrayBuffer()),
  };
}

export async function verifyCompletionObserver(path: string) {
  const provenance = await Bun.file(path + ".provenance.json").json();
  assert.equal(provenance.native_pin, completion.starstream, "Native observer differs from the completion pin");
  assert.equal(provenance.observer_sha256, sha256(await Bun.file(path).arrayBuffer()));
  assert.deepEqual(provenance.source_hashes, await sourceHashes());
}
