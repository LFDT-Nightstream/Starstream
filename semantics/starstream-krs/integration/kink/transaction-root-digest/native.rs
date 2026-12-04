use std::io;

use neo_application::event_commitment::{EventCommitmentState, fold_blocks};
use starstream_interleaving_prover::{Error, Unsatisfied, transaction_commitment};
use starstream_interleaving_spec::interleaver::interleave_transaction_with_inputs;

fn typed_owner(id: CoroutineId) -> serde_json::Value {
    match id {
        Coord(index) => serde_json::json!({ "Coord": index }),
        Utxo(index) => serde_json::json!({ "Utxo": index }),
        CoroutineId::Token(index) => serde_json::json!({ "Token": index }),
    }
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let request: serde_json::Value = serde_json::from_reader(io::stdin().lock())?;
    let observation = match std::env::args().nth(1).as_deref() {
        Some("--commitment") => {
            let statement = serde_json::from_value(request["statement"].clone())?;
            let roots = serde_json::from_value(request["trace_commitments"].clone())?;
            match transaction_commitment(&statement, &roots) {
                Ok(digest) => serde_json::json!({ "digest": digest }),
                Err(Error::Unsatisfied(Unsatisfied::TransactionStatement)) => {
                    serde_json::json!({ "refused": "TransactionStatement" })
                }
                Err(Error::Unsatisfied(Unsatisfied::TransactionCommitment)) => {
                    serde_json::json!({ "refused": "TransactionCommitment" })
                }
                Err(error) => return Err(error.into()),
            }
        }
        Some("--fold") => {
            let blocks: Vec<[u64; 8]> = serde_json::from_value(request)?;
            if blocks.iter().flatten().any(|&word| word >= F::ORDER_U64) {
                return Err("block contains a noncanonical field word".into());
            }
            let blocks: Vec<_> = blocks.into_iter().map(|block| block.map(F::new)).collect();
            let digest =
                fold_blocks(EventCommitmentState::new([F::new(0); 4]), &blocks).canonical_u64();
            serde_json::json!({ "digest": digest })
        }
        None => observe_trace(request)?,
        Some(mode) => return Err(format!("unknown observer mode {mode}").into()),
    };
    serde_json::to_writer(io::stdout().lock(), &observation)?;
    Ok(())
}

fn observe_trace(
    request: serde_json::Value,
) -> Result<serde_json::Value, Box<dyn std::error::Error>> {
    let trace: Trace = serde_json::from_value(request["trace"].clone())?;
    let statement: TransactionStatement = serde_json::from_value(request["statement"].clone())?;
    let changed: TraceCommitments = serde_json::from_value(request["trace_commitments"].clone())?;
    let consumed = statement.outputs.is_empty();
    let (expected_trace, expected_statement, roots, owners) =
        fixture_with_handle(consumed, ResourceHandle(7));
    assert_eq!(trace, expected_trace);
    assert_eq!(statement, expected_statement);
    assert!(roots.keys().eq(changed.keys()));
    let mut changed_ids = roots.iter().filter_map(|(id, original)| {
        let altered = changed.get(id).unwrap();
        (altered != original).then_some((*id, *original, *altered))
    });
    let (changed_id, original, altered) = changed_ids.next().expect("one changed owner");
    assert!(changed_ids.next().is_none());
    let mut flipped = original;
    flipped[0] ^= 1;
    assert_eq!(altered, flipped);
    let changed_owner = CoroutineId::from_packed(changed_id).expect("typed changed owner");

    let instances = [Coord(1), Utxo(0)].map(|id| {
        Trace::new(
            trace
                .0
                .iter()
                .zip(&owners)
                .filter(|(_, owner)| **owner == Some(id))
                .map(|(step, _)| step.clone()),
        )
    });
    let input_methods: Vec<_> = statement
        .inputs
        .iter()
        .map(|input| input.methods.clone())
        .collect();
    let replay = interleave_transaction_with_inputs(&instances, &input_methods, &[])?;
    assert_eq!(replay.trace, trace);
    assert_eq!(replay.statement, statement);

    let original_digest = transaction_commitment(&replay.statement, &roots)?;
    let supplied_digest = transaction_commitment(&replay.statement, &changed)?;
    assert_ne!(original_digest, supplied_digest);
    Ok(serde_json::json!({
            "projection": {
                "event_owners": owners.into_iter().map(|owner| owner.map(typed_owner)).collect::<Vec<_>>(),
                "output_slots": replay.statement.outputs.iter().map(|output| output.utxo).collect::<Vec<_>>(),
                "utxo_lifecycle": if consumed { "Consumed" } else { "Live" },
                "output_count": replay.statement.outputs.len(),
            },
            "digest": {
                "packed_owner": changed_id,
                "owner": typed_owner(changed_owner),
                "original_root": original,
                "supplied_root": altered,
                "original_transaction_digest": original_digest,
                "supplied_transaction_digest": supplied_digest,
            },
    }))
}
