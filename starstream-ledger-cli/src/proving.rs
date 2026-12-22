use anyhow::Context as _;
use starstream_ledger::Transaction;
use starstream_ledger::client::runtime::{
    Client, JointTransactionProver, ProofEngine, TracedCall, verify_joint_transaction_proof,
};
use tracing::info;
use wasmtime_wizer::Wizer;

/// Prover of the transaction of a coordination script call, if `prove` is set.
pub fn prover(prove: bool) -> Option<JointTransactionProver> {
    prove.then(|| JointTransactionProver::new(ProofEngine::Optimized))
}

/// Verify the proof `prover` attached to `tx` and log its timings, failing if
/// `execution` failed. Without a prover, return `execution`.
pub async fn verify(
    prover: Option<JointTransactionProver>,
    execution: wasmtime::Result<TracedCall>,
    tx: &Transaction,
    client: &impl Client,
    engine: &wasmtime::Engine,
    wizer: &Wizer,
) -> anyhow::Result<wasmtime::Result<TracedCall>> {
    let Some(mut prover) = prover else {
        return Ok(execution);
    };
    let call = execution?;
    verify_joint_transaction_proof(&mut prover, tx, client, engine, wizer)
        .await
        .context("the attached transaction proof does not verify")?;
    let timings = call.proof_timings.context("missing proof timings")?;
    info!(circuits_reused = timings.circuits_reused,
            setup = ?timings.phases.setup, proving = ?timings.phases.proving,
            compression = ?timings.phases.compression, proof_bytes = tx.proof.len(),
            "proved and verified the transaction");
    Ok(Ok(call))
}
