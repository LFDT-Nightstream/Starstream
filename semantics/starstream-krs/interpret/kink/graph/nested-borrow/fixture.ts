import { join } from "node:path";

export const entry = "nested-borrow.star";
export const sourcePath = join(import.meta.dir, entry);
export const artifactPath = join(import.meta.dir, "generated/checked.json");
export const selectors = [
  "Owner reads after left borrow",
  "Owner reads after right borrow",
  "Untaken nested retirement",
  "Owner reads after nested retirement",
] as const;
