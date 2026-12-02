import { join } from "node:path";

export const cases = [
  "alias-after", "alias-same-spelling", "exclusive-direct",
  "loop-one-site", "loop-two-sites", "loop-dead-two", "loop-rechecked",
] as const;

export function fixture(id: string) {
  if (!cases.some(candidate => candidate === id)) throw Error("Unknown ABI usage control " + id);
  const folder = ["loop-one-site", "loop-two-sites"].includes(id) ? "../shadowing/fixtures" : "fixtures";
  return join(import.meta.dir, folder, id + ".star");
}
