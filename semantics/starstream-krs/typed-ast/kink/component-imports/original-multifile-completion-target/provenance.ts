import { join } from "node:path";
import { observerIdentity } from "../../component-exports/original-single-file/native-reference";

export { pinnedFile, pin, repository } from "../../component-exports/original-single-file/native-reference";
export const nativeSource = join(import.meta.dir, "observe-native.rs");
export const oraclePath = (directory: string) => join(directory, "observe-workspace-imports");

export function provenance(directory: string) {
  return observerIdentity(oraclePath(directory), nativeSource);
}
