import { join } from "node:path";

export const cases = [
  "aliased-transition",
  "branch-then-direct",
  "direct-then-loop",
  "direct-transition",
  "fresh-after-branch",
  "same-alias-twice",
  "unreachable-after-return",
] as const;

export function fixture(id: string) {
  if (!cases.some(candidate => candidate === id)) throw Error("Unknown ABI use control " + id);
  return join(import.meta.dir, "fixtures", id + ".star");
}
