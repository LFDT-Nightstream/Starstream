import { join, resolve } from "node:path";

export const packageDirectory = Bun.env.STARSTREAM_KRS_DIR
  ? resolve(Bun.env.STARSTREAM_KRS_DIR)
  : resolve(import.meta.dir, "../../..");

export const testName = "Parameter shadow";
export const fixtures = {
  "parameter-shadow.star": { case: "parameter-shadow", native: "runtime" },
  "renamed-parameter-shadow.star": { case: "renamed-parameter-shadow", native: "codegen" },
} as const;

export function sourcePath(entry: string) {
  return join(import.meta.dir, "fixtures", entry);
}
