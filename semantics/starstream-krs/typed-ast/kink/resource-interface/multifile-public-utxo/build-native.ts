import { join } from "node:path";
import { buildPinnedSnapshotObserver } from "../../../../integration/kink/handoffs/native-ledger-oracle/snapshot-archive";
import { pin, sha256 } from "../../event-interface/multifile-public-utxo/provenance";

const nativeSource = join(import.meta.dir, "observe-native.rs");
export const defaultOracle = join(import.meta.dir, ".native-oracle");

export async function provenance(oracle: string) {
  return {
    native_pin: pin,
    observer_sha256: sha256(await Bun.file(oracle).arrayBuffer()),
    source_sha256: sha256(await Bun.file(nativeSource).arrayBuffer()),
  };
}

if (import.meta.main) {
  const [archive, output = defaultOracle] = Bun.argv.slice(2);
  await buildPinnedSnapshotObserver(archive, nativeSource, output,
    ["serde_json", "starstream_compiler", "starstream_runtime", "starstream_to_wasm", "starstream_types", "wasmtime"], true);
  await Bun.write(output + ".provenance.json", JSON.stringify(await provenance(output), null, 2) + "\n");
}
