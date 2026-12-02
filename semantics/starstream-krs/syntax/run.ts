import { resolve } from "node:path";
import { runDefinition } from "../krs-run";

export function parseSource(source: string): unknown {
  const parsed = runDefinition("starstream-syntax", "parse", resolve(source));
  if (parsed.class !== "finished" || parsed.cells.ast === undefined) {
    throw new Error(`Failed to parse ${source}`);
  }
  return parsed.cells.ast;
}

if (import.meta.main) {
  const [, , source, ...extra] = Bun.argv;
  if (source === undefined || extra.length > 0) {
    throw new Error("Usage: bun syntax/run.ts <source.star>");
  }
  console.log(JSON.stringify(parseSource(source), null, 2));
}
