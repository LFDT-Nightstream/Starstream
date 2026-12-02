import { join } from "node:path";

export const source = join(import.meta.dir, "../../../../typecheck/diagnostics-kink/cases/codegen/generic-token-detach.star");
export const companion = join(import.meta.dir, "../../../../../../starstream-to-wasm/tests/inputs/token_attach.star");
export const nativeOracle = join(import.meta.dir, "../../../../target/debug/starstream-native-oracle");
