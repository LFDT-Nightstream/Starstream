import assert from "node:assert/strict";
import { resolve } from "node:path";
import { parseExactJson } from "../starstream-krs/krs-run";
import { compareCommitment } from "./kink/transaction-commitment/comparators/observe-native";

type Words = (number | bigint)[];
type Scheduled = {
  coordinators: number[];
  utxos: number[];
  tokens: number[];
  instances: unknown[][];
  statement: {
    entry: { resource_ids: number[]; script: number[]; arguments: Words };
    inputs: { storage: Words; methods: number[][] }[];
    outputs: { utxo: number; storage: Words; methods: number[][] }[];
    input_tokens: never[];
    output_tokens: never[];
    signers: Words;
  };
};

// The transaction context reserves Coord(0). Match coroutine_ids in the
// proving runtime, checking that each process occurs exactly once.
export function scheduleCommitment(schedule: Scheduled) {
  const { instances, statement, coordinators, utxos, tokens } = schedule;
  assert.equal(tokens.length + statement.input_tokens.length + statement.output_tokens.length, 0);
  const traces: Record<number, unknown[]> = {};
  const assigned = new Set<number>();
  function assign(process: number, packed: number) {
    assert.ok(Number.isInteger(process) && instances[process] && !assigned.has(process), "invalid process binding");
    assigned.add(process);
    traces[packed] = instances[process];
  }
  coordinators.forEach((process, index) => assign(process, (index + 1) * 4));
  utxos.forEach((process, index) => assign(process, index * 4 + 1));
  assert.equal(assigned.size, instances.length);
  const oracle = Bun.env.STARSTREAM_DIGEST_BOUNDARY_ORACLE ??
    resolve(import.meta.dir, "../../target/debug/starstream-interleaving-oracle");
  const run = Bun.spawnSync([oracle, "--trace-roots"], { stdin: Buffer.from(JSON.stringify(traces,
    (_, v) => typeof v === "bigint" ? JSON.rawJSON(v.toString()) : v)) });
  assert.equal(run.exitCode, 0, run.stderr.toString());
  const roots = parseExactJson(run.stdout.toString()) as Record<string, Words>;
  const answer = compareCommitment({ Encode: { roots, statement: { Statement: {
    entry: { Entry: statement.entry },
    inputs: statement.inputs.map(Input => ({ Input })),
    outputs: statement.outputs.map(Output => ({ Output })),
    input_tokens: [], output_tokens: [], signers: statement.signers,
  } } } });
  assert.ok("digest" in answer, "native verifier refused the scheduled transaction");
  return answer.digest;
}
