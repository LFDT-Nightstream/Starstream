use std::collections::{BTreeMap, HashMap};
use std::{fs, io::Write, path::Path, time::Instant};

use anyhow::{Context as _, ensure};
use sha2::{Digest as _, Sha256};
use starstream_ledger::Transaction;
use starstream_ledger::client::runtime::{
    Ctx, ProofEngine, TransactionProver, call_coordination_script, compile_contract,
    verify_transaction_proof,
};
use wasmtime::Store;
use wasmtime_wizer::Wizer;

use crate::common;
use crate::fixture::{AUTHORIZED_AMOUNT, ProofFixture};

const WASM: &str = "authorized-amount.wasm";
const SUBMISSION: &str = "create.cbor";

pub(super) async fn measure(output: &Path) -> anyhow::Result<()> {
    ensure!(
        fs::read_dir(output)?.next().is_none(),
        "expected an empty output directory"
    );
    let engine = &*common::ENGINE;
    let wizer = Wizer::new();
    let wasm = common::compile_contract(AUTHORIZED_AMOUNT)?;
    let ledger = ProofFixture {
        wasm: &wasm,
        previous: None,
    };
    let mut imports = HashMap::new();
    let contract = compile_contract(
        &ledger,
        engine,
        &wizer,
        &wasm,
        &Sha256::digest(&wasm).into(),
        &mut imports,
    )
    .await?;
    let create = contract.get_coordination_script("create")?;
    let mut prover = TransactionProver::new(ProofEngine::Optimized);
    let mut cold = Vec::new();
    let mut warm = Vec::new();
    for pass in 0..=3 {
        let mut store = Store::new(engine, Ctx::default());
        let started = Instant::now();
        let (created, traced) = call_coordination_script(
            &mut store,
            &ledger,
            &wizer,
            &contract,
            &wasm,
            &create,
            &mut imports,
            vec![],
            BTreeMap::default(),
            &mut [],
            &mut vec![],
            Some(&mut prover),
        )
        .await?;
        let call = traced?;
        let capture_prove_ns = started.elapsed().as_nanos();
        let bytes = minicbor::to_vec(&created)?;
        let decoded: Transaction = minicbor::decode(&bytes)?;
        let verify = Instant::now();
        verify_transaction_proof(&mut prover, &decoded, &ledger, engine, &wizer).await?;
        let end = Instant::now();
        let elapsed = (end - started).as_nanos();
        let (timings, sizes) = call.proof_stats.context("missing joint proof")?;
        assert_eq!(call.execution.traces.len(), 2);
        assert_eq!(call.programs.len(), 1);
        assert!(created.inputs.is_empty());
        assert_eq!(created.outputs.len(), 1);
        assert_eq!(timings.instances, 2);
        assert_eq!(timings.circuit_reused, pass > 0);
        assert!(sizes.joint > 0);
        eprintln!(
            "SAMPLE through_first_verify_ns={elapsed} capture_prove_ns={capture_prove_ns} first_verify_ns={} setup_ns={} proving_ns={} compression_ns={} joint_bytes={} submitted_proof_bytes={} transaction_bytes={}",
            (end - verify).as_nanos(),
            timings.setup.as_nanos(),
            timings.proving.as_nanos(),
            timings.compression.as_nanos(),
            sizes.joint,
            created.proof.len(),
            bytes.len(),
        );
        if pass == 0 {
            cold = bytes;
        } else {
            ensure!(bytes == cold, "create submission changed between captures");
            warm.push(elapsed);
            if let [a, b] = warm.as_slice()
                && 10 * a.max(b) <= 11 * a.min(b)
            {
                break;
            }
        }
    }
    fs::File::create_new(output.join(WASM))?.write_all(&wasm)?;
    fs::File::create_new(output.join(SUBMISSION))?.write_all(&cold)?;
    Ok(())
}

pub(super) async fn verify(output: &Path) -> anyhow::Result<()> {
    let wasm = fs::read(output.join(WASM))?;
    let transaction = minicbor::decode(&fs::read(output.join(SUBMISSION))?)?;
    let ledger = ProofFixture {
        wasm: &wasm,
        previous: None,
    };
    verify_transaction_proof(
        &mut TransactionProver::new(ProofEngine::Optimized),
        &transaction,
        &ledger,
        &common::ENGINE,
        &Wizer::new(),
    )
    .await?;
    Ok(())
}
