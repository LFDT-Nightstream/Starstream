import { join } from "node:path";
import { buildPinnedSnapshotObserver } from "../handoffs/native-ledger-oracle/snapshot-archive";

await buildPinnedSnapshotObserver(Bun.argv[2], join(import.meta.dir, "observe-native.rs"),
  Bun.env.STARSTREAM_SPINNER_ORACLE ?? join(import.meta.dir, "observe-native"),
  ["serde_json", "sha2", "starstream_compiler", "starstream_runtime", "starstream_to_wasm", "tokio", "tracing", "wasmtime"], true);
