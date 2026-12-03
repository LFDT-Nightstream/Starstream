import assert from "node:assert/strict";
import { join, resolve } from "node:path";

export const workspace = resolve(Bun.env.STARSTREAM_KRS_DIR ?? join(import.meta.dir, "../../../.."));
export const repository = resolve(workspace, "../..");
export const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const entries = ["callback-write-return.star", "callback-write-reject.star"] as const;
export type Entry = typeof entries[number];
export const action = { CallExport: { name: "run", arguments: [] } };
export const nativeName = "starstream-pinned-callback-resource-probe";
export const nativeBase = join(workspace, "integration/kink/handoffs/native-ledger-oracle");
export const nativeTarget = resolve(Bun.env.CARGO_TARGET_DIR ?? join(nativeBase, "target"));
export const native = Bun.env.STARSTREAM_CALLBACK_RESOURCE_ORACLE ?? join(nativeTarget, "debug", nativeName);
export const sourcePath = (entry: Entry) => join(import.meta.dir, "fixtures", entry);
export const artifactPath = (entry: Entry) => join(import.meta.dir, "generated", entry.replace(/\.star$/, ".json"));
export const digest = (value: string | ArrayBufferView) => new Bun.CryptoHasher("sha256").update(value).digest("hex");
export async function sources() {
  const [completed, rejected] = await Promise.all(entries.map(entry => Bun.file(sourcePath(entry)).text()));
  const readback = "        emit Log(counter.get());\n";
  assert.equal(completed.split(readback).length, 2);
  assert.equal(rejected, completed.replace(readback, readback + "        raise Reject();\n"));
  return [completed, rejected];
}
