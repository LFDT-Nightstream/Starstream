import { join } from "node:path";
import { observerIdentity } from "../../../../../typed-ast/kink/component-exports/original-single-file/native-reference";

export { pin, pinnedFile, repository, sha256 } from "../../../../../typed-ast/kink/component-exports/original-single-file/native-reference";
export const nativeSource = join(import.meta.dir, "observe-native.rs");
export const runtimeCommon = "starstream-runtime/tests/common/mod.rs";
export const oraclePath = (root: string) => join(root, "observe-embedded-outputs");

export function provenance(directory: string) {
  return observerIdentity(oraclePath(directory), nativeSource);
}
