use std::path::PathBuf;

use anyhow::Context as _;
use starstream_ledger::Transaction;
use starstream_ledger::client::runtime::{
    Client, PglPackages, PglTransactionProver, TracedCall, WasmSize, verify_pgl_transaction_proof,
};
use tracing::info;
use wasmtime_wizer::Wizer;

/// Prover of the transaction of a coordination script call, if `prove` is set. Clap requires
/// the F′ and interleaving directories with `prove`.
pub fn prover(
    prove: bool,
    fprime: Option<PathBuf>,
    small: Option<PathBuf>,
    interleaving: Option<PathBuf>,
) -> anyhow::Result<Option<PglTransactionProver>> {
    let (true, Some(fprime), Some(interleaving)) = (prove, fprime, interleaving) else {
        return Ok(None);
    };
    Ok(Some(PglTransactionProver::new(PglPackages {
        fprime,
        wasm: small
            .into_iter()
            .map(|dir| (WasmSize::Small, dir))
            .collect(),
        interleaving,
    })?))
}

/// Verify the proof `prover` attached to `tx` and log its timings, failing if
/// `execution` failed. Without a prover, return `execution`.
pub async fn verify(
    prover: Option<PglTransactionProver>,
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
    let verified = verify_pgl_transaction_proof(&mut prover, tx, client, engine, wizer)
        .await
        .context("the attached transaction proof does not verify")?;
    let timings = call.proof_stats.as_ref().context("missing proof timings")?;
    for (run, timing) in timings.runs.iter().enumerate() {
        info!(run, witness = ?timing.witness, ivc = ?timing.ivc, "run proof timings");
    }
    info!(
        runs = timings.runs.len(),
        compression = ?timings.joint,
        verification = ?verified.joint,
        "proved and verified the transaction"
    );
    Ok(Ok(call))
}
