import { resolve } from "node:path";
import { KrsExecutionError, runDefinition } from "../krs-run";

export class SourceParseError extends Error {}

function sourceRejected(diagnostics: string): boolean {
  try {
    const records = diagnostics.trim().split("\n").map(line => JSON.parse(line) as {
      schema_version: number; severity: string; stage: string; kind: string; code: string;
    });
    if (!records.every(record => record?.schema_version === 2)) return false;
    const errors = records.filter(record => record.severity === "error");
    return errors.length === 1 && errors[0].stage === "native" &&
      errors[0].kind === "author" && errors[0].code === "krs::exec::parse";
  } catch {
    return false;
  }
}

export function parseSource(source: string): unknown {
  let parsed: ReturnType<typeof runDefinition>;
  try {
    parsed = runDefinition("starstream-syntax", "parse", "--message-format", "json", resolve(source));
  } catch (error) {
    if (error instanceof KrsExecutionError && sourceRejected(error.stderr)) {
      throw new SourceParseError(`Failed to parse ${source}`, { cause: error });
    }
    throw error;
  }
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
