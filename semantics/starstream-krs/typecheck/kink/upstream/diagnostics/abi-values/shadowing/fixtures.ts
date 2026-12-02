import { join } from "node:path";

const defects = new Set(["same-spelling-alias", "different-abi-shadow-debits-outer"]);
const controls = new Set([
  "same-spelling-alias-renamed",
  "different-abi-shadow-debits-outer-renamed",
  "nested-fresh-shadow-narrowing",
  "loop-one-site",
  "loop-two-sites",
  "true-outer-use-after-shadow",
]);
export const sources = [...defects, ...controls];

export function fixture(id: string) {
  if (defects.has(id)) return { reportNativeDefect: true, path: join(import.meta.dir, "../cases", id + ".star") };
  if (controls.has(id)) return { reportNativeDefect: false, path: join(import.meta.dir, "fixtures", id + ".star") };
  throw Error(`Unknown ABI shadowing fixture ${id}`);
}
