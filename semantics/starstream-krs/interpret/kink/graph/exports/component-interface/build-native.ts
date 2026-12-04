import { resolve } from "node:path";
import { buildPinnedSnapshotObserver } from "../../../../../integration/kink/handoffs/native-ledger-oracle/snapshot-archive";

const [, , archive, output] = Bun.argv;
if (!archive || !output || Bun.argv.length !== 4) {
  throw new Error("Usage: bun build-native.ts <pinned Starstream archive> <output executable>");
}
await buildPinnedSnapshotObserver(archive, resolve(import.meta.dir, "observe-native.rs"), output,
  ["serde_json", "starstream_compiler", "starstream_runtime", "starstream_to_wasm", "starstream_types", "wasmtime"], true);
