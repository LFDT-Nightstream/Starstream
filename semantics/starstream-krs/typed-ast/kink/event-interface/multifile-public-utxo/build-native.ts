import { buildPinnedSnapshotObserver } from "../../../../integration/kink/handoffs/native-ledger-oracle/snapshot-archive";
import { defaultOracle, nativeSource, provenance } from "./provenance";

await buildPinnedSnapshotObserver(Bun.argv[2], nativeSource, defaultOracle,
  ["serde_json", "starstream_compiler", "starstream_runtime", "starstream_to_wasm", "starstream_types", "wasmtime"], true);
await Bun.write(defaultOracle + ".provenance.json", JSON.stringify(await provenance(defaultOracle), null, 2) + "\n");
