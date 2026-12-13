// Run from any directory with KRS pointing to the configured krs executable.
import { fileURLToPath } from "node:url";

export const packageDirectory = fileURLToPath(new URL("./", import.meta.url));
const krs = Bun.env.KRS ?? "krs";

type End = { class: string; reason?: string; cells: Record<string, unknown> };

export class KrsExecutionError extends Error {
  constructor(readonly stderr: string) {
    super(stderr);
  }
}

export function runDefinition(packageName: string, facet: string, ...input: string[]): End {
  const result = Bun.spawnSync(
    [krs, "run", "--package", packageName, "--definition", facet, "--output", "end", ...input],
    { cwd: packageDirectory, stdout: "pipe", stderr: "pipe" },
  );
  if (result.exitCode !== 0) throw new KrsExecutionError(result.stderr.toString());

  return parseExactJson(result.stdout.toString()) as End;
}

export function parseExactJson(json: string): unknown {
  // Retain exact decimal integers when a typed term crosses a CLI boundary.
  return JSON.parse(json, (_key, value, context) =>
    typeof value === "number" && !Number.isSafeInteger(value) && /^-?\d+$/.test(context.source)
      ? JSON.rawJSON(context.source)
      : value,
  );
}
