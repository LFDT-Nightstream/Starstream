use std::{collections::BTreeMap, path::PathBuf};

use starstream_proving_runtime::{EncodedPglProof, PglPackages, PglProof, PglTransactionProver};

pub fn runtime() -> wasmtime::Result<PglTransactionProver> {
    let path = |name| {
        std::env::var_os(name)
            .map(PathBuf::from)
            .ok_or_else(|| wasmtime::format_err!("missing {name}"))
    };
    let mut runtime = PglTransactionProver::new(PglPackages {
        fprime: path("PGL_LIVE_FPRIME")?,
        wasm: BTreeMap::new(),
        interleaving: path("PGL_LIVE_INTERLEAVING")?,
    })?;
    runtime.configure_wasm_packages(
        path("PGL_LIVE_AUTOMATIC_DIR")?,
        path("PGL_LIVE_MEMORY_EMITTER")?,
    );
    runtime.require_installed_verifier_packages()?;
    Ok(runtime)
}

pub fn decode(bytes: &[u8]) -> wasmtime::Result<PglProof> {
    let encoded: EncodedPglProof = minicbor::decode(bytes)?;
    encoded.decode_proof()
}

pub fn method_call_verification(
    wasm: &[u8],
    proof: &PglProof,
) -> wasmtime::Result<starstream_proving_runtime::PreparedVerification> {
    use starstream_proving_runtime::{VerificationProgram, prepare_verification};
    let digest = <sha2::Sha256 as sha2::Digest>::digest(wasm).into();
    prepare_verification(
        &[VerificationProgram {
            wasm,
            coordination_exports: &["example"],
            contract_digest: &digest,
            is_original_image: true,
            input_tokens: &[],
            input_utxos: &[],
            new_tokens: &[],
            new_utxos: &[(0, "method-call-utxo".into())],
        }],
        proof.circuit_sizes()?,
    )
}

pub fn assert_coroutine_order(bytes: &[u8], ids: &[u32]) -> wasmtime::Result<()> {
    let mut decoder = minicbor::Decoder::new(bytes);
    decoder.array()?;
    assert_eq!(decoder.array()?, Some(ids.len() as u64));
    for id in ids {
        assert_eq!(decoder.array()?, Some(4));
        assert_eq!(decoder.u32()?, *id);
        for _ in 0..3 {
            decoder.skip()?;
        }
    }
    Ok(())
}

pub fn with_run_claims(
    bytes: &[u8],
    claims: &[pgl_runs::live::RunClaim],
) -> wasmtime::Result<PglProof> {
    use starstream_interleaving_prover::proving::encoded_run::EncodedRun;
    let mut decoder = minicbor::Decoder::new(bytes);
    decoder.array()?;
    decoder.skip()?;
    decoder.skip()?;
    let start = decoder.position();
    decoder.skip()?;
    let mut wire = bytes[..start].to_vec();
    let encoded: Vec<_> = claims.iter().map(EncodedRun::from).collect();
    minicbor::encode(encoded, &mut wire)?;
    wire.extend_from_slice(&bytes[decoder.position()..]);
    decode(&wire)
}
