import { join } from "node:path";
import { observerIdentity } from "../original-single-file/native-reference";

export { pinnedFile, repository } from "../original-single-file/native-reference";

export const nativeSource = join(import.meta.dir, "observe-native.rs");
export const oraclePath = (root: string) => join(root, "observe-named-aggregate-types");

export function provenance(directory: string) {
  return observerIdentity(oraclePath(directory), nativeSource);
}
