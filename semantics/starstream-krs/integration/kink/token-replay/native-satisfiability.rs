//! Check the minted payment's original and altered circuit inputs.

use anyhow::{Context, Result, bail, ensure};
use serde_json::{Value, json};
use starstream_interleaving_prover::{
    CoroutineId, Error, TraceCommitments, Unsatisfied, verify_sat, verify_transaction_sat,
};
use starstream_interleaving_spec::{
    QuintVerifier, Step, Trace, interleaver::InterleavedTransaction,
};

use super::{proving_harness::encoded_chain, token_trace};

const BATCH_SIZE: usize = 16;

fn check(transaction: &InterleavedTransaction, roots: &TraceCommitments) -> Result<Value> {
    let statement = &transaction.statement;
    ensure!(
        statement.input_tokens.is_empty() && statement.output_tokens.len() == 1,
        "expected a single freshly minted token output"
    );
    verify_transaction_sat(&transaction.trace, BATCH_SIZE, statement, roots)
        .context("original mint transaction must satisfy the circuit")?;
    verify_sat(&transaction.execution, &statement.signers)
        .context("original mint execution must satisfy the circuit")?;

    let mut missing = statement.clone();
    missing.output_tokens.clear();
    match verify_transaction_sat(&transaction.trace, BATCH_SIZE, &missing, roots) {
        Err(Error::Unsatisfied(Unsatisfied::Memory(_))) => {}
        result => bail!("removing the token output must fail a circuit memory check: {result:?}"),
    }

    let mut changed = transaction.execution.clone();
    let (index, constructor) = changed
        .0
        .iter_mut()
        .enumerate()
        .find_map(|(index, step)| match step {
            Step::EnterMint { constructor, .. } => Some((index, constructor)),
            _ => None,
        })
        .context("expected a mint callback entry")?;
    constructor.0[0] ^= 1;
    match verify_sat(&changed, &statement.signers) {
        Err(Error::Unsatisfied(Unsatisfied::Constraint {
            step, constraint, ..
        })) if step == index && constraint == "entry takes the called identity" => {}
        result => {
            bail!("changing the selector must fail the mint entry identity check: {result:?}")
        }
    }

    Ok(json!({
        "Satisfiability": {
            "missing_token_output": true,
            "changed_mint_selector": true,
        },
    }))
}

pub(crate) async fn observe(inputs: &Value) -> Result<Value> {
    if let Some(instances) = inputs.get("instances") {
        return observe_projected(serde_json::from_value(instances.clone())?);
    }
    let execution = token_trace::capture(inputs).await?;
    observation(&execution.transaction, &execution.commitments)
}

fn observation(transaction: &InterleavedTransaction, roots: &TraceCommitments) -> Result<Value> {
    Ok(json!({
        "statement": transaction.statement,
        "tokens": transaction.tokens.iter().map(|index| index.0).collect::<Vec<_>>(),
        "rejections": check(transaction, roots)?,
    }))
}

fn observe_projected(instances: Vec<Trace>) -> Result<Value> {
    let transaction =
        starstream_interleaving_spec::interleaver::interleave_transaction(&instances)?;
    QuintVerifier::new()?
        .verify_transaction(&transaction.trace, &transaction.statement)
        .context("original guest transaction must replay in Quint")?;
    // These roots bind the original logical guest histories for this diagnostic.
    let roots = transaction
        .coordinators
        .iter()
        .enumerate()
        .map(|(id, process)| (CoroutineId::Coord(1 + id as u32), process))
        .chain(
            transaction
                .utxos
                .iter()
                .enumerate()
                .map(|(id, process)| (CoroutineId::Utxo(id as u32), process)),
        )
        .chain(
            transaction
                .tokens
                .iter()
                .enumerate()
                .map(|(id, process)| (CoroutineId::Token(id as u32), process)),
        )
        .map(|(coroutine, process)| (coroutine.encoded(), encoded_chain(&instances[process.0])))
        .collect();
    observation(&transaction, &roots)
}
