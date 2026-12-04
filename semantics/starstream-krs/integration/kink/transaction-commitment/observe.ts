import assert from "node:assert/strict";
import { join } from "node:path";
import { packageDirectory, runDefinition } from "../../../krs-run";
import { parseInterleaverJson, stringifyInterleaverJson, type Root } from "../handoffs/interleave";

type Input = { storage: Root; methods: number[][] };
type InputToken = { owner: number; storage: Root };
type Output = Input & { utxo: number };
type OutputToken = InputToken & { token: number };
type Commitment = {
  statement: {
    entry: { script: number[]; arguments: Root };
    inputs: Input[];
    input_tokens: InputToken[];
    outputs: Output[];
    output_tokens: OutputToken[];
    signers: (number | bigint)[];
  };
  trace_commitments: Record<string, Root>;
};
type Refusal = "TransactionStatement" | "TransactionCommitment";
type KrsInteger = number | string | ReturnType<typeof JSON.rawJSON>;
type Result = { Transcript: { blocks: KrsInteger[][] } } | { Refused: { reason: Refusal } };

const oracle = Bun.env.STARSTREAM_DIGEST_BOUNDARY_ORACLE;
assert.ok(oracle, "Set STARSTREAM_DIGEST_BOUNDARY_ORACLE to the pinned proof-free observer");
const manifest = join(packageDirectory, "../starstream-interleaving-krs/Cargo.toml");

function runNative(mode: "--commitment" | "--fold", bytes: Uint8Array): { digest: Root } | { refused: Refusal } {
  const run = Bun.spawnSync([oracle!, mode], { stdin: bytes });
  assert.equal(run.exitCode, 0, run.stderr.toString());
  return parseInterleaverJson(run.stdout.toString());
}

function fieldWord(value: KrsInteger) {
  if (typeof value === "number") {
    assert.ok(Number.isSafeInteger(value));
    return value;
  }
  const decimal = typeof value === "string" ? value : value.rawJSON;
  assert.match(decimal, /^\d+$/);
  return BigInt(decimal);
}

function modelCommitment({ statement, trace_commitments }: Commitment) {
  const pgm = { Encode: {
    statement: { Statement: {
      entry: { Entry: statement.entry },
      inputs: statement.inputs.map(input => ({ Input: input })),
      input_tokens: statement.input_tokens.map(input => ({ Input: input })),
      outputs: statement.outputs.map(output => ({ Output: output })),
      output_tokens: statement.output_tokens.map(output => ({ Output: output })),
      signers: statement.signers,
    } },
    roots: { $map: Object.entries(trace_commitments).map(([id, words]) => [Number(id), { $list: words }]) },
  } };
  const end = runDefinition("starstream-interleaving-krs", "transaction-commitment", "--manifest-path", manifest,
    "--input", `PGM=${stringifyInterleaverJson(pgm)}`);
  const result = end.cells.result as Result;
  if ("Refused" in result) {
    assert.equal(end.class, "refused");
    return { refused: result.Refused.reason };
  }
  assert.equal(end.class, "finished", end.reason);
  assert.ok(result.Transcript.blocks.length, "Expected a commitment transcript");
  const blocks = result.Transcript.blocks.map(block => block.map(fieldWord));
  if (Bun.argv.includes("--detail")) console.error(stringifyInterleaverJson(blocks));
  return runNative("--fold", Buffer.from(stringifyInterleaverJson(blocks)));
}

const request = await Bun.stdin.json() as { protocol: string; inputs: { source: { $hex: string } } };
assert.equal(request.protocol, "kink-implementation/6");
const bytes = Buffer.from(request.inputs.source.$hex, "hex");
const observation = Bun.argv.includes("--native")
  ? runNative("--commitment", bytes)
  : modelCommitment(parseInterleaverJson(bytes.toString()) as Commitment);
console.log(JSON.stringify({ end: "final", cells: { diagnostic: stringifyInterleaverJson(observation) }, readings: [] }));
