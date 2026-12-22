mod common;

use rayon::ThreadPoolBuilder;
use starstream_proving_runtime::{Engine, TransactionProver, decode_captured_execution};

#[tokio::test]
#[ignore = "requires trusted Nightstream packages; run with --release --features proof-tests -- --ignored"]
async fn warm_proof_on_the_only_global_rayon_worker_verifies() -> wasmtime::Result<()> {
    ThreadPoolBuilder::new().num_threads(1).build_global()?;
    let (common::TracedExecution { wasm, .. }, registry) =
        common::trace_coordination_script_with_registry(common::MINIMAL_METHOD_CALL, "example")
            .await?;
    let execution = decode_captured_execution(&registry, [])?;
    let mut prover = TransactionProver::new(Engine::Optimized);
    let (cold, _) = ThreadPoolBuilder::new()
        .build()?
        .install(|| prover.prove(&registry, &execution))?;
    let expected = cold
        .interleaving
        .to_bytes()
        .map_err(wasmtime::Error::from_anyhow)?;
    let cold_sizes = cold.through_bytes()?.1;
    drop(cold);

    let (warm, timings) = rayon::scope(|_| {
        assert_eq!(rayon::current_thread_index(), Some(0));
        assert_eq!(rayon::current_num_threads(), 1);
        prover.prove(&registry, &execution)
    })?;
    assert!(timings.interleaving_circuit_reused);
    assert!(timings.wasm.iter().all(|phase| phase.circuit_reused));
    let (warm, warm_sizes) = warm.through_bytes()?;
    assert_eq!(warm_sizes.wasm, cold_sizes.wasm);
    assert!(
        warm.interleaving
            .to_bytes()
            .map_err(wasmtime::Error::from_anyhow)?
            == expected
    );
    use starstream_interleaving_prover::CoroutineId::{Coord, Utxo};
    assert!(
        warm.instances
            .iter()
            .map(|item| item.coroutine)
            .eq([Coord(1), Utxo(0)].map(|id| id.encoded()))
    );
    let verification = common::prepare_contract_verification(
        &wasm,
        "example",
        warm.instances.iter().map(|instance| instance.size),
    )?;
    prover.verify(&warm, &verification, &execution.transaction.statement)
}
