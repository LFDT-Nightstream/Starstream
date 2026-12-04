import { resolve } from "node:path";
import { readToml } from "../../../../kink-evidence";

const workspace = resolve(import.meta.dir, "../../../..");
const repository = resolve(workspace, "../..");
const { reference_target: { starstream: revision } } = await readToml<{
  reference_target: { starstream: string };
}>(resolve(workspace, "docs/semantics-roadmap.toml"));
const path = "starstream-interleaving-prover/tests/transaction_conformance.rs";
const result = Bun.spawnSync(["git", "-C", repository, "show", `${revision}:${path}`]);
if (!result.success) throw new Error(result.stderr.toString());
const source = result.stdout.toString();

function extract(pattern: RegExp, description: string): string {
  const text = pattern.exec(source)?.[1];
  if (!text) throw new Error(`Missing ${description} at ${revision}`);
  return text;
}

const entry = extract(/(const ENTRY:[\s\S]*?const UNIT:[^\n]+;)/, "entry and method constants");
const fixture = extract(/(\nfn fixture\(consumed: bool\)[\s\S]*?\nfn expected\([\s\S]*?\n\})/, "fixture and event commitment construction");
const cases = extract(/fn transaction_digest_rejects_wrong_instance_roots\(\) \{([\s\S]*?\[0\] \^= 1;)/,
  "consumed variants and changed commitments");
const batchSize = extract(/verify_transaction_sat\(&trace, (\d+), &statement, &changed\)/, "circuit batch size");
const imports = `#![allow(dead_code)]
use neo_math::F;
use p3_field::PrimeField64;
use starstream_interleaving_prover::CoroutineId::{Coord, Utxo};
use starstream_interleaving_prover::{CoroutineId, TraceCommitments};
use starstream_interleaving_spec::{
    EntryCall, InputUtxo, MethodHash, OutputUtxo, ResourceHandle,
    StarstreamValue, Step, Trace, TransactionStatement, events,
};`;
const [mode] = Bun.argv.slice(2);
if (mode === "--precircuit") {
  const start = fixture.indexOf("fn fixture_with_handle(");
  if (start < 0) throw new Error("Missing exact fixture implementation");
  const capture = fixture.slice(start)
    .replace("TraceCommitments) {", "TraceCommitments, Vec<Option<CoroutineId>>) {")
    .replace("(trace, statement, commitments)", "(trace, statement, commitments, owners)");
  const observer = await Bun.file(resolve(import.meta.dir, "../../transaction-root-digest/native.rs")).text();
  console.log(`// Proof-free observer for Starstream ${revision}.
${imports}
${entry}
${capture}
${observer}`);
} else {
  console.log(`// Fixture exporter for Starstream ${revision}.
${imports}

${entry}
${fixture}

fn main() {${cases}
            let id = match CoroutineId::from_packed(*id).unwrap() {
                Coord(index) => format!("coord-{index}"),
                Utxo(index) => format!("utxo-{index}"),
                CoroutineId::Token(index) => format!("token-{index}"),
            };
            let variant = if consumed { "consumed" } else { "retained" };
            let input = serde_json::json!({
                "batch_size": ${batchSize},
                "trace": trace,
                "statement": statement,
                "trace_commitments": changed,
            });
            println!("{variant}-{id}\\t{}", input);
        }
    }
}`);
}
