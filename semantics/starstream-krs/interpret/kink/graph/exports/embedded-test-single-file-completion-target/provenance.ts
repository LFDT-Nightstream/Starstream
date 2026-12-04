import { join } from "node:path";
import { observerIdentity } from "../../../../../typed-ast/kink/component-exports/original-single-file/native-reference";

export { pinnedFile, repository } from "../../../../../typed-ast/kink/component-exports/original-single-file/native-reference";

export const nativeSource = join(import.meta.dir, "observe-native.rs");
export const oraclePath = (root: string) => join(root, "observe-single-file-tests");

export function provenance(directory: string) {
  return observerIdentity(oraclePath(directory), nativeSource);
}
