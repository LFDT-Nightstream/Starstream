import assert from "node:assert/strict";
import { join, resolve } from "node:path";
import { parseExactJson, runDefinition } from "../../../../starstream-krs/krs-run";

const repository = Bun.env.STARSTREAM_REPOSITORY ?? resolve(import.meta.dir, "../../../../..");

type WireInteger = number | string | bigint;
type Storage = { storage: WireInteger[] };
type MethodStorage = Storage & { methods: WireInteger[][] };
type TokenOwner = Storage & { owner: WireInteger };
type Statement = {
  entry: { Entry: { resource_ids: WireInteger[]; script: WireInteger[]; arguments: WireInteger[] } };
  inputs: { Input: MethodStorage }[];
  input_tokens: { Input: TokenOwner }[];
  outputs: { Output: MethodStorage & { utxo: WireInteger } }[];
  output_tokens: { Output: TokenOwner & { token: WireInteger } }[];
  signers: WireInteger[];
};
type RootsInput = Record<string, WireInteger[]> | [WireInteger, WireInteger[]][];
type Program = { Encode: { statement: { Statement: Statement }; roots: RootsInput } };
type Request = { protocol: string; inputs: { request: Program } };
type NativeAnswer = { refused: "TransactionStatement" | "TransactionCommitment" } | { digest: WireInteger[] };

const oracle = Bun.env.STARSTREAM_DIGEST_BOUNDARY_ORACLE
  ?? join(repository, "target/debug/starstream-interleaving-oracle");
function words(input: unknown) {
  return JSON.stringify(input, (_key, value) => {
    if (typeof value === "bigint") return JSON.rawJSON(String(value));
    if (typeof value === "string") {
      assert.match(value, /^-?\d+$/);
      return JSON.rawJSON(value);
    }
    return value;
  });
}

function observe(mode: "--commitment" | "--fold", input: unknown): NativeAnswer {
  const run = Bun.spawnSync([oracle, mode], { stdin: Buffer.from(words(input)) });
  assert.equal(run.exitCode, 0, run.stderr.toString());
  return parseExactJson(run.stdout.toString()) as NativeAnswer;
}


export function compareCommitment(program: Program): NativeAnswer {
  const { statement: { Statement: statement }, roots } = program.Encode;
  const traceCommitments: Record<string, WireInteger[]> = Array.isArray(roots)
    ? Object.fromEntries(roots.map(([key, value]) => [String(key), value]))
    : roots;
  const nativeInput = {
    statement: {
      entry: statement.entry.Entry,
      inputs: statement.inputs.map(({ Input }) => Input),
      input_tokens: statement.input_tokens.map(({ Input }) => Input),
      outputs: statement.outputs.map(({ Output }) => Output),
      output_tokens: statement.output_tokens.map(({ Output }) => Output),
      signers: statement.signers,
    },
    trace_commitments: traceCommitments,
  };
  const answer = observe("--commitment", nativeInput);
  if ("refused" in answer) return answer;
  // The acceptance view alone cannot distinguish two successful encodings.
  // Fold the model's actual blocks with the same primitive used by the verifier.
  const pgm = { Encode: {
    statement: { Statement: statement },
    roots: { $map: Object.entries(traceCommitments).map(([key, value]) => [Number(key), { $list: value }]) },
  } };
  const model = runDefinition("starstream-interleaving-krs", "transaction-commitment",
    "--manifest-path", join(import.meta.dir, "../../../Cargo.toml"), "--input", "PGM=" + words(pgm));
  assert.equal(model.class, "finished", model.reason);
  const { Transcript: { blocks } } = model.cells.result as { Transcript: { blocks: WireInteger[][] } };
  const folded = observe("--fold", blocks);
  assert.equal(words(folded), words(answer), "KRS transcript fold differs from native commitment");
  return answer;
}

if (import.meta.main) {
  // KINK may send integer words either as JSON numbers or as decimal strings.
  // Preserve numeric tokens before Bun can round them to a JS number.
  const request = parseExactJson(await Bun.stdin.text()) as Request;
  assert.equal(request.protocol, "kink-implementation/6");
  const answer = compareCommitment(request.inputs.request);
  console.log(JSON.stringify("refused" in answer
    ? { end: "rejected", refused: { end: "crate::transaction_commitment::refused", reason: answer.refused }, readings: [] }
    : { end: "final", cells: {}, readings: [] }));
}
