import { join } from "node:path";

export const cases = [
  "storage-scope-after-failed-conformance",
  "storage-scope-after-valid-conformance",
] as const;

export function fixture(id: string) {
  if (!cases.some(candidate => candidate === id)) throw Error("Unknown UTXO scope isolation case " + id);
  return join(import.meta.dir, "fixtures", id + ".star");
}
