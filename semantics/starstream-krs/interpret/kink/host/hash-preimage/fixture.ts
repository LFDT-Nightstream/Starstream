import { resolve } from "node:path";
import { packageDirectory } from "../../../../krs-run";

export const entry = "inputs/require_hash_preimage.star";
export const nativeSource = resolve(packageDirectory, "../../starstream-to-wasm/tests", entry);
export const cases = [
  { id: "matching", description: "Succeeds when matching", operands: [1, 1] },
  { id: "nonmatching", description: "Fails when not matching", operands: [1, 2] },
  { id: "alive", description: "Alive UTXO", operands: [1] },
] as const;

export async function bytes(path: string) {
  return { $hex: Buffer.from(await Bun.file(path).arrayBuffer()).toString("hex") };
}
