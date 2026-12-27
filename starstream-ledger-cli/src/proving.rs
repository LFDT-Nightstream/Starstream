use anyhow::Context as _;
use starstream_ledger::Transaction;
use starstream_ledger::client::runtime::{
    Client, ProofEngine, TracedCall, TransactionProver, verify_transaction_proof,
};
use tracing::info;
use wasmtime_wizer::Wizer;

/// Prover of the transaction of a coordination script call, if `prove` is set.
pub fn prover(prove: bool) -> Option<TransactionProver> {
    prove.then(|| TransactionProver::new(ProofEngine::Optimized))
}

/// Verify the proof `prover` attached to `tx` and log its timings, failing if
/// `execution` failed. Without a prover, return `execution`.
pub async fn verify(
    prover: Option<TransactionProver>,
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
    verify_transaction_proof(&mut prover, tx, client, engine, wizer)
        .await
        .context("the attached transaction proof does not verify")?;
    let (timings, sizes) = call.proof_stats.as_ref().context("missing proof timings")?;
    info!(
        instances = timings.instances,
        circuit_reused = timings.circuit_reused,
        setup = ?timings.setup,
        proving = ?timings.proving,
        compression = ?timings.compression,
        joint_bytes = sizes.joint,
        "proved and verified the transaction"
    );
    Ok(Ok(call))
}
