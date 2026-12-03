import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";

export const directory = join(packageDirectory, "../../starstream-to-wasm/tests/multifile/cross_contract");
export const entry = "main.star";
export const files = [entry, "other.star"];
export const cases = {
  "run-export": { CallExport: { name: "run", arguments: [] } },
  "anonymous-test": { RunTest: { module: entry, index: 0 } },
};
