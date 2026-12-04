import { join, resolve } from "node:path";

export const entry = "persisted-coordinator.star";
export const sourcePath = join(import.meta.dir, "fixtures", entry);
export const artifactPath = join(import.meta.dir, "generated/checked.json");
export const snapshotPath = join(import.meta.dir, "generated/hydrated.json");
export const pin = "87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a";
export const nativeName = "starstream-pinned-persisted-callback-probe";
export const workspace = join(import.meta.dir, "../../../..");
export const repository = join(workspace, "../..");
export const nativeBase = join(workspace, "integration/kink/handoffs/native-ledger-oracle");
export const nativeTarget = resolve(Bun.env.CARGO_TARGET_DIR ?? join(nativeBase, "target"));
export const native = Bun.env.STARSTREAM_PERSISTED_CALLBACK_ORACLE ?? join(nativeTarget, "debug", nativeName);
export const handle = 5;
export const declaration = (kind: string, name: string) => ({ Declared: { module: entry, kind, name } });
export const resource = declaration("Utxo", "Counter");
export const get = { CallResourceMethod: {
  handle, target: declaration("Method", "Counter::get"), arguments: [],
} };
export const invoke = (name: string) => ({ CallExport: {
  name, arguments: [{ Handle: { id: handle, resource } }],
} });
