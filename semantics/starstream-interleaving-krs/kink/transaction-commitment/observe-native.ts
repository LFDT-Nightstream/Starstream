import assert from "node:assert/strict";

type WireInteger = number | string;
type Storage = { storage: WireInteger[] };
type MethodStorage = Storage & { methods: WireInteger[][] };
type TokenOwner = Storage & { owner: WireInteger };
type Statement = {
  entry: { Entry: { script: WireInteger[]; arguments: WireInteger[] } };
  inputs: { Input: MethodStorage }[];
  input_tokens: { Input: TokenOwner }[];
  outputs: { Output: MethodStorage & { utxo: WireInteger } }[];
  output_tokens: { Output: TokenOwner & { token: WireInteger } }[];
  signers: WireInteger[];
};
type Program = { Encode: { statement: { Statement: Statement }; roots: Record<string, WireInteger[]> } };
type Request = { protocol: string; inputs: { request: Program } };
type NativeAnswer = { refused: "TransactionStatement" | "TransactionCommitment" } | { digest: WireInteger[] };

const oracle = Bun.env.STARSTREAM_DIGEST_BOUNDARY_ORACLE;
assert.ok(oracle, "Set STARSTREAM_DIGEST_BOUNDARY_ORACLE to the pinned proof-free observer");
const request = await Bun.stdin.json() as Request;
assert.equal(request.protocol, "kink-implementation/6");
const { statement: { Statement: statement }, roots } = request.inputs.request.Encode;
const nativeInput = {
  statement: {
    entry: statement.entry.Entry,
    inputs: statement.inputs.map(({ Input }) => Input),
    input_tokens: statement.input_tokens.map(({ Input }) => Input),
    outputs: statement.outputs.map(({ Output }) => Output),
    output_tokens: statement.output_tokens.map(({ Output }) => Output),
    signers: statement.signers,
  },
  trace_commitments: roots,
};
const run = Bun.spawnSync([oracle, "--commitment"], {
  stdin: Buffer.from(JSON.stringify(nativeInput, (_key, value) => {
    if (typeof value === "string") {
      assert.match(value, /^-?\d+$/);
      return JSON.rawJSON(value);
    }
    return value;
  })),
});
assert.equal(run.exitCode, 0, run.stderr.toString());
const answer: NativeAnswer = JSON.parse(run.stdout.toString());
if ("refused" in answer) {
  console.log(JSON.stringify({ end: "rejected", refused: {
    end: "crate::transaction_commitment::refused", reason: answer.refused,
  }, readings: [] }));
} else {
  console.log(JSON.stringify({ end: "final", cells: {}, readings: [] }));
}
