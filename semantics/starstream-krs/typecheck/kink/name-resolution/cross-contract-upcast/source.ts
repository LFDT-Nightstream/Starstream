import { join } from "node:path";
import { packageDirectory } from "../../../../krs-run";

export const fixture = join(packageDirectory, "typecheck/diagnostics-kink/cases/codegen/cross-contract-upcast");
export const entry = "main.star";
export const dependency = "provider.star";
