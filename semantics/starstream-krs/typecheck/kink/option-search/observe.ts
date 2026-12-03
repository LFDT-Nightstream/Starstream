import { ok, strictEqual } from "node:assert";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { parseSource } from "../../../syntax/run";

type KastNode = {
  label?: { name: string };
  args?: KastNode[];
  token?: string;
};
type SearchReport = {
  search: { complete: boolean; solutions: { state: { term: KastNode } }[] };
};

const { protocol, inputs } = JSON.parse(await Bun.stdin.text()) as {
  protocol: string;
  inputs: { source: { $hex: string } };
};
if (protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
const source = Buffer.from(inputs.source.$hex, "hex").toString("utf8");

function supportedRefusal(reason: unknown) {
  if (reason === "non-exhaustive-match" || reason === "unreachable-pattern") return reason;
  throw new Error(`Unexpected Option match refusal ${reason}`);
}

function nativeDiagnostic() {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? `${packageDirectory}target/debug/starstream-native-oracle`;
  const result = Bun.spawnSync([oracle, "--check"], {
    stdin: Buffer.from(JSON.stringify({ protocol, inputs: { pgm: { $text: source } } })),
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const answer = JSON.parse(result.stdout.toString());
  if (answer.end === "final") return "accepted";
  strictEqual(answer.end, "rejected");
  return supportedRefusal(answer.refused?.reason);
}

async function searchDiagnostic() {
  const directory = await mkdtemp(join(tmpdir(), "starstream-option-search-"));
  try {
    const sourcePath = join(directory, "main.star");
    const casePath = join(directory, "case.json");
    await Bun.write(sourcePath, source);
    await Bun.write(casePath, JSON.stringify({ inputs: { PGM: parseSource(sourcePath) } }));
    const result = Bun.spawnSync([
      Bun.env.KRS ?? "krs", "search", "--package", "starstream-typecheck", "--definition", "main",
      "--case", casePath, "--mode", "final", "--output", "json",
    ], { cwd: packageDirectory });
    if (result.exitCode !== 0) throw new Error(result.stderr.toString());
    const { search } = JSON.parse(result.stdout.toString()) as SearchReport;
    strictEqual(search.complete, true, "Expected exhaustive final search");
    strictEqual(search.solutions.length, 1, "Expected one final checker state");
    const cells = search.solutions[0].state.term.args;
    const cell = (name: string) => cells?.find((candidate) => candidate.label?.name === name)?.args?.[0];
    const outcome = cell("<outcome>")?.token;
    const definitions = cell("<typedProgram>")?.args?.[0];
    ok(definitions, "Expected the typed program cell");
    if (outcome === '"completed"') {
      strictEqual(definitions.label?.name, "ListItem");
      strictEqual(definitions.args?.[0]?.label?.name, "definitionScript");
      return "accepted";
    }
    strictEqual(outcome, '"rejected"');
    strictEqual(definitions.label?.name, ".List");
    const reason = cell("<reason>")?.token;
    return supportedRefusal(reason === undefined ? undefined : JSON.parse(reason));
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
}

const diagnostic = Bun.argv[2] === "--native" ? nativeDiagnostic() : await searchDiagnostic();
console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
