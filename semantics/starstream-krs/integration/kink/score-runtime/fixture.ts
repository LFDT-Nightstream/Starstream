import { resolve } from "node:path";
import { readToml } from "../../../kink-evidence";

export const repository = resolve(import.meta.dir, "../../../../..");
export const sourceFile = "examples/score.star";
export const entry = "score.star";
export const exportName = "example";

export async function pinnedRevision() {
  const { target } = await readToml<{ target: string }>(
    resolve(import.meta.dir, "../../../docs/kink-upstream-migration.toml"),
  );
  return target;
}
