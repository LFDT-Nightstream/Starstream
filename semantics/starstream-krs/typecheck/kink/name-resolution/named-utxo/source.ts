import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";

export const fixtureRoot = join(packageDirectory, "../../starstream-to-wasm/tests/multifile/public_utxo");
export const entry = "main.star";
export const dependency = "counter.star";
export const testLabel = "Call a public method on an imported UTXO";
