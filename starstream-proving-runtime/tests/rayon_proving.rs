pub mod common;

use rayon::ThreadPoolBuilder;
use starstream_interleaving_prover::CoroutineId::{Coord, Utxo};
use starstream_proving_runtime::decode_captured_execution;

#[tokio::test]
#[ignore = "requires trusted PGL packages; run in release mode"]
async fn warm_proof_on_the_only_global_rayon_worker_verifies() -> wasmtime::Result<()> {
    ThreadPoolBuilder::new().num_threads(1).build_global()?;
    let (traced, registry) =
        common::trace_coordination_script_with_registry(common::MINIMAL_METHOD_CALL, "example")
            .await?;
    let execution = decode_captured_execution(&registry, [])?;
    let mut prover = common::proof::runtime()?;
    let cold = ThreadPoolBuilder::new()
        .build()?
        .install(|| prover.prove(&registry, &execution, false))?;
    assert!(cold.setup.is_some());
    let expected = minicbor::to_vec(cold.encode_proof())?;
    drop(cold);
    let warm = rayon::scope(|_| {
        assert_eq!(rayon::current_thread_index(), Some(0));
        assert_eq!(rayon::current_num_threads(), 1);
        prover.prove(&registry, &execution, false)
    })?;
    assert!(warm.setup.is_none());
    let bytes = minicbor::to_vec(warm.encode_proof())?;
    assert_eq!(bytes, expected);
    common::proof::assert_coroutine_order(&bytes, &[Coord(1).encoded(), Utxo(0).encoded()])?;
    let proof = common::proof::decode(&bytes)?;
    let verification = common::proof::method_call_verification(&traced.wasm, &proof)?;
    common::proof::runtime()?.verify(&proof, &verification, &execution.transaction.statement)?;
    Ok(())
}
