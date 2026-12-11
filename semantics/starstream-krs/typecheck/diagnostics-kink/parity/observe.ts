import { join } from "node:path";
import { packageDirectory } from "../../../krs-run";
import { loadFixtureGraph, type WorkspaceFixture } from "../../../syntax/kink/workspace-fixture";
import { checkAst, checkGraph } from "../../run";
import { ledgerRuntimeBindings } from "../../../../starstream-ledger-krs/wit-bindings";

// Translate independent KRS diagnostic families into the native code vocabulary.
// A generic mismatch is deliberately left as a generic mismatch.
const codes = new Map([
  ["unbound-name", "E0001"],
  ["duplicate-local", "E0002"],
  ["duplicate-parameter", "E0002"],
  ["assignment-mismatch", "E0003"],
  ["immutable-assignment", "E0004"],
  ["unsigned-negation", "E0005"],
  ["unary-mismatch", "E0005"],
  ["binary-operand-mismatch", "E0006"],
  ["condition-not-bool", "E0007"],
  ["try-subject-must-be-unit", "E0008"],
  ["record-field-type", "E0008"],
  ["effect-handler-result-mismatch", "E0008"],
  ["return-mismatch", "E0009"],
  ["missing-return", "E0010"],
  ["unknown-parameter-type", "E0011"],
  ["type-already-defined", "E0012"],
  ["function-already-defined", "E0013"],
  ["duplicate-struct-field", "E0014"],
  ["duplicate-enum-variant", "E0015"],
  ["unknown-record-constructor", "E0016"],
  ["unknown-namespace", "E0017"],
  ["unknown-record-field", "E0018"],
  ["duplicate-record-initializer", "E0019"],
  ["missing-record-field", "E0020"],
  ["non-exhaustive-match", "E0027"],
  ["unreachable-pattern", "E0028"],
  ["not-callable", "E0029"],
  ["call-argument-count", "E0030"],
  ["call-argument-type", "E0031"],
  ["runtime-not-required", "E0038"],
  ["raise-not-required", "E0038"],
  ["runtime-required", "E0039"],
  ["raise-required", "E0039"],
  ["wrong-call-keyword", "E0040"],
  ["with-requires-effect", "E0041"],
  ["mint-explicit-result", "E0043"],
  ["literal-out-of-range", "E0044"],
  ["public-binding-requires-disclosure", "E0045"],
  ["explicit-disclosure-required", "E0045"],
  ["abi-method-not-found", "E0048"],
  ["yield-outside-constructor", "E0051"],
  ["token-missing-mint", "E0052"],
  ["token-missing-impl", "E0053"],
  ["token-duplicate-impl", "E0054"],
  ["reserved-abi-name", "E0055"],
  ["let-else-fallthrough", "E0058"],
  ["resume-outside-method", "E0061"],
  ["value-in-if-without-else", "E0062"],
  ["mint-own-token", "E0066"],
  ["borrowed-holder-by-value", "E0067"],
]);

type Request = {
  protocol: string;
  inputs: Pick<WorkspaceFixture, "source"> & Partial<Omit<WorkspaceFixture, "source">>;
};

function nativeDiagnostic(request: string): string {
  const oracle = Bun.env.STARSTREAM_NATIVE_ORACLE ?? join(packageDirectory, "target/debug/starstream-native-oracle");
  const result = Bun.spawnSync([oracle, "--graph-check"], {
    stdin: Buffer.from(request), stdout: "pipe", stderr: "pipe",
  });
  if (result.exitCode !== 0) throw new Error(result.stderr.toString());
  const answer = JSON.parse(result.stdout.toString()) as { end: string; refused?: { reason: string } };
  if (answer.end === "final") return "accepted";
  if (answer.end !== "rejected" || answer.refused === undefined) {
    throw new Error(`Native compiler did not answer with a check result (${answer.end})`);
  }
  // Source attribution and rendering are covered by the diagnostic snapshot corpus.
  return answer.refused.reason.split("|")
    .map((diagnostic) => diagnostic.replace(/^type:(entry|dependency):/, "type:"))
    .join("|");
}

async function krsDiagnostic({ inputs }: Request, catalog: unknown): Promise<string> {
  const graph = await loadFixtureGraph({
    source: inputs.source,
    entry_path: inputs.entry_path ?? "main.star",
    fixture_paths: inputs.fixture_paths ?? [],
    fixture_sources: inputs.fixture_sources ?? [],
    workspace: inputs.workspace ?? false,
  });
  const result = inputs.workspace || inputs.fixture_sources?.length
    ? checkGraph(graph, catalog)
    : checkAst(graph.Modules.modules[0].Module.source, catalog);
  if (result.class === "finished" && result.cells.outcome === "completed") return "accepted";
  if (result.class === "refused" && result.cells.outcome === "rejected") {
    const reason = result.reason ?? "unknown";
    return "type:" + (codes.get(reason) ?? reason);
  }
  throw new Error(`KRS checker did not answer with a check result (${result.class}, ${result.cells.outcome})`);
}

try {
  const raw = await Bun.stdin.text();
  const request = JSON.parse(raw) as Request;
  if (request.protocol !== "kink-implementation/6") throw new Error("Unsupported KINK protocol");
  const mode = Bun.argv[2];
  const diagnostic = mode === "--native" ? nativeDiagnostic(raw) : await krsDiagnostic(request,
    mode === "--ledger-wit" ? ledgerRuntimeBindings()
      : await Bun.file(join(packageDirectory, "../cardano-ledger-krs/starstream-wit-bindings.json")).json());
  console.log(JSON.stringify({ end: "final", cells: { diagnostic }, readings: [] }));
} catch (error) {
  console.log(JSON.stringify({ end: "could-not-apply", reason: String(error), readings: [] }));
}
