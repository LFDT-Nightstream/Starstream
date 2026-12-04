import { join } from "node:path";

export const entry = "mutable-tuple-sequencing.star";
export const sourcePath = join(import.meta.dir, entry);
export const artifactPath = join(import.meta.dir, "generated/checked.json");
export const selectors = [
  "Terminal mutable tuple",
  "Mutable tuple with continuation",
  "Direct return value",
] as const;
