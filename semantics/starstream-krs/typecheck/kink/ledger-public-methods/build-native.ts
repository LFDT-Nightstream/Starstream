import { join } from "node:path";
import { buildPinnedSnapshotObserver } from "../../../integration/kink/handoffs/native-ledger-oracle/snapshot-archive";

await buildPinnedSnapshotObserver(Bun.argv[2], join(import.meta.dir, "pinned-compile.rs"),
  Bun.env.STARSTREAM_PINNED_COMPONENT_ORACLE ?? join(import.meta.dir, "pinned-compile"),
  ["starstream_compiler", "starstream_to_wasm"]);
