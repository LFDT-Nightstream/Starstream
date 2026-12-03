import { join } from "node:path";

export const entry = "concrete-utxo-result.star";
export const source = join(import.meta.dir, entry);
export const cases = [
  { id: "consume", label: "Consume returned UTXO" },
  { id: "retain", label: "Retain returned UTXO" },
  { id: "trap", label: "Reject wrong stored value" },
] as const;
