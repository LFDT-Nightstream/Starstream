import { join } from "node:path";

export const workspace = join(import.meta.dir, "../../../../../starstream-to-wasm/tests/multifile/cross_contract");
export const entry = "main.star";
export const files = [entry, "other.star"];
