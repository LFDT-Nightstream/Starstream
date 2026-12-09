use super::*;

use std::collections::BTreeMap;
use std::path::PathBuf;
use std::time::Instant;

use starstream_ledger::client::runtime::{
    CompiledContract, PglPackages, PglTransactionProver, ProofEngine, attach_pgl_piecewise_proof,
    attach_pgl_proof, attach_proof, prepare_verification, prove, prove_pgl,
    verify_pgl_piecewise_transaction_proof, verify_pgl_transaction_proof,
};
use starstream_proving_runtime::{TransactionStatement, WasmProfile, WasmSize};

struct CreateFixture {
    engine: Engine,
    wizer: Wizer,
    contract: CompiledContract,
    wasm: Vec<u8>,
}

impl CreateFixture {
    async fn new() -> anyhow::Result<Self> {
        let wasm = authorized_amount_contract()?;
        let mut config = wasmtime::Config::default();
        starstream_ledger::configure_wasmtime(&mut config);
        let engine = Engine::new(&config)?;
        let wizer = Wizer::new();
        let contract = compile_contract(
            &TestClient(None),
            &engine,
            &wizer,
            &wasm,
            None,
            &mut HashMap::new(),
        )
        .await?;
        Ok(Self {
            engine,
            wizer,
            contract,
            wasm,
        })
    }

    async fn capture(&self) -> anyhow::Result<(Store<Ctx>, TracedCall, Transaction)> {
        let mut store = Store::new(&self.engine, Ctx::default());
        let create = self.contract.get_coordination_script("create")?;
        let (transaction, call) = call_coordination_script(
            &mut store,
            &TestClient(None),
            &self.wizer,
            &self.contract,
            &self.wasm,
            &create,
            &mut HashMap::new(),
            vec![],
            &mut [],
            &mut vec![],
            None,
        )
        .await?;
        let call = call?;
        ensure!(
            call.programs.len() == 1 && call.execution.traces.len() == 2,
            "unexpected create capture"
        );
        ensure!(
            transaction.inputs.is_empty() && transaction.outputs.len() == 1,
            "unexpected create ledger effects"
        );
        Ok((store, call, transaction))
    }

    fn client(&self) -> ProofFixture<'_> {
        ProofFixture {
            wasm: &self.wasm,
            previous: None,
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
struct Identity {
    statement: TransactionStatement,
    roots: BTreeMap<u32, [u64; 4]>,
    commitment: [u64; 4],
}

fn identity(
    pass: &str,
    backend: &str,
    statement: TransactionStatement,
    roots: BTreeMap<u32, [u64; 4]>,
    commitment: [u64; 4],
) -> anyhow::Result<Identity> {
    ensure!(
        roots.keys().copied().eq([1, 2]),
        "unexpected create coroutine roots"
    );
    eprintln!(
        "LIVE_CREATE identity backend={backend} pass={pass} commitment={commitment:?} roots={roots:?} statement={statement:?}"
    );
    Ok(Identity {
        statement,
        roots,
        commitment,
    })
}

fn changed_statement(statement: &TransactionStatement) -> TransactionStatement {
    let mut changed = statement.clone();
    changed.entry.arguments.0[0] ^= 1;
    changed
}

async fn nightstream_pass(
    fixture: &CreateFixture,
    prover: &mut TransactionProver,
    pass: &str,
    cold_start: Instant,
) -> anyhow::Result<Identity> {
    let capture_start = Instant::now();
    let (store, call, mut transaction) = fixture.capture().await?;
    let capture = capture_start.elapsed();
    let statement = &call.execution.transaction.statement;
    let start = Instant::now();
    let (proof, phases) = prove(&store, &call.execution, prover)?;
    let prove_wall = start.elapsed();
    drop(store);

    let start = Instant::now();
    let expected = prepare_verification(&call.programs, proof.instances.iter().map(|i| i.size))?;
    let prepare = start.elapsed();
    let start = Instant::now();
    prover.verify(&proof, &expected, statement)?;
    let first_verify = start.elapsed();
    let through_first_verify = cold_start.elapsed();

    let start = Instant::now();
    let sizes = attach_proof(
        &mut transaction,
        Sha256::digest(&fixture.wasm).into(),
        "create",
        statement,
        &proof,
    )?;
    let ledger_bytes = transaction.proof.len();
    let wire = minicbor::to_vec(&transaction)?;
    let decoded: Transaction = minicbor::decode(&wire)?;
    let roundtrip = start.elapsed();
    let start = Instant::now();
    verify_transaction_proof(
        prover,
        &decoded,
        &fixture.client(),
        &fixture.engine,
        &fixture.wizer,
    )
    .await?;
    let full_verify = start.elapsed();
    eprintln!(
        "LIVE_CREATE proof_digest backend=nightstream pass={pass} sha256={:x}",
        Sha256::digest(&transaction.proof)
    );
    ensure!(
        prover
            .verify(&proof, &expected, &changed_statement(statement))
            .is_err(),
        "Nightstream accepted a changed statement"
    );

    if std::env::var_os("PGL_LIVE_SMALL").is_some() && std::env::var_os("PGL_LIVE_MEDIUM").is_none()
    {
        ensure!(
            proof
                .instances
                .iter()
                .map(|i| i.size)
                .eq([WasmSize::Small; 2]),
            "both Nightstream WASM proofs must use Small"
        );
    }
    for (wasm, bytes) in phases.wasm.iter().zip(&sizes.wasm) {
        eprintln!(
            "LIVE_CREATE run backend=nightstream pass={pass} coroutine={:?} size={:?} reused={} setup_ns={} proving_ns={} compression_ns={} bytes={bytes}",
            wasm.coroutine,
            wasm.size,
            wasm.circuit_reused,
            wasm.phases.setup.as_nanos(),
            wasm.phases.proving.as_nanos(),
            wasm.phases.compression.as_nanos()
        );
    }
    eprintln!(
        "LIVE_CREATE run backend=nightstream pass={pass} coroutine=interleaving reused={} setup_ns={} proving_ns={} compression_ns={} bytes={}",
        phases.interleaving_circuit_reused,
        phases.interleaving.setup.as_nanos(),
        phases.interleaving.proving.as_nanos(),
        phases.interleaving.compression.as_nanos(),
        sizes.interleaving
    );
    eprintln!(
        "LIVE_CREATE totals backend=nightstream pass={pass} capture_ns={} prove_api_ns={} prove_compress_ns={} summed_setup_ns={} summed_proving_ns={} summed_compression_ns={} prepare_verification_ns={} first_verify_ns={} through_first_verify_ns={} roundtrip_ns={} full_verify_ns={} component_bytes={} ledger_proof_bytes={ledger_bytes}",
        capture.as_nanos(),
        prove_wall.as_nanos(),
        phases.prove_compress_wall.as_nanos(),
        phases.total.setup.as_nanos(),
        phases.total.proving.as_nanos(),
        phases.total.compression.as_nanos(),
        prepare.as_nanos(),
        first_verify.as_nanos(),
        through_first_verify.as_nanos(),
        roundtrip.as_nanos(),
        full_verify.as_nanos(),
        sizes.total()
    );
    identity(
        pass,
        "nightstream",
        statement.clone(),
        proof.trace_roots(),
        proof.commitment(statement)?,
    )
}

async fn pgl_pass(
    fixture: &CreateFixture,
    prover: &mut PglTransactionProver,
    pass: &str,
    cold_start: Instant,
    standalone: bool,
) -> anyhow::Result<Identity> {
    let capture_start = Instant::now();
    let (store, call, mut transaction) = fixture.capture().await?;
    let capture = capture_start.elapsed();
    let statement = &call.execution.transaction.statement;
    let start = Instant::now();
    let proof = prove_pgl(&store, &call.execution, prover, standalone)?;
    let prove_wall = start.elapsed();
    drop(store);

    let start = Instant::now();
    let expected = prepare_verification(&call.programs, proof.circuit_sizes()?)?;
    let prepare = start.elapsed();
    let start = Instant::now();
    let verify = prover.verify(&proof, &expected, statement)?;
    let first_verify = start.elapsed();
    let through_first_verify = cold_start.elapsed();

    let start = Instant::now();
    attach_pgl_proof(
        &mut transaction,
        Sha256::digest(&fixture.wasm).into(),
        "create",
        statement,
        &proof,
    )?;
    let ledger_bytes = transaction.proof.len();
    let wire = minicbor::to_vec(&transaction)?;
    let decoded: Transaction = minicbor::decode(&wire)?;
    let roundtrip = start.elapsed();
    let start = Instant::now();
    let full = verify_pgl_transaction_proof(
        prover,
        &decoded,
        &fixture.client(),
        &fixture.engine,
        &fixture.wizer,
    )
    .await?;
    let full_verify = start.elapsed();
    let sizes = proof.circuit_sizes()?;
    let (joint_bytes, standalone_bytes) = proof.component_sizes();
    let small_only = std::env::var_os("PGL_LIVE_SMALL").is_some()
        && std::env::var_os("PGL_LIVE_MEDIUM").is_none();
    let automatic = proof.automatic_geometry();
    if let Some(g) = automatic {
        eprintln!(
            "PGL_AUTOMATIC pass={pass} rom_bits={} ram_bits={} slots={} max_segments={} sizing_ns={}",
            g.r,
            g.mu,
            g.b_ops,
            g.s_max,
            proof.sizing.as_nanos()
        );
    }
    if (small_only || automatic.is_some()) && !standalone {
        ensure!(
            automatic.is_some() || sizes == [WasmSize::Small; 2],
            "both WASM proofs must use Small"
        );
        ensure!(
            joint_bytes > 0 && standalone_bytes.is_empty(),
            "expected one joint proof"
        );
        for run in 0..3 {
            for field in [0, 1] {
                let range = cbor_item(&transaction.proof, &[4, 2, run, field])?;
                ensure!(
                    minicbor::decode::<u64>(&transaction.proof[range])? == 1,
                    "run {run} did not use one step and one segment"
                );
            }
        }
        if pass == "cold" {
            reject_changed_joint_claims(prover, &decoded, fixture, automatic.is_some()).await?;
        }
    }
    if let Some(directory) = std::env::var_os("PGL_TEST_EXPORT_WIRE") {
        let directory = std::path::Path::new(&directory);
        std::fs::write(directory.join(format!("{pass}-transaction.cbor")), &wire)?;
        if pass == "cold" {
            std::fs::write(directory.join("create-transaction.cbor"), &wire)?;
            std::fs::write(directory.join("submitted-proof.cbor"), &decoded.proof)?;
        }
    }
    eprintln!(
        "PGL_JOINT_ARTIFACT pass={pass} profiles={sizes:?} joint_bytes={joint_bytes} standalone_count={} prepared_key_bytes={} ledger_bytes={} transaction_sha256={:x}",
        standalone_bytes.len(),
        prover.prepared_key_bytes(),
        wire.len(),
        Sha256::digest(&wire)
    );
    eprintln!(
        "LIVE_CREATE proof_digest backend=pgl pass={pass} sha256={:x}",
        Sha256::digest(&transaction.proof)
    );
    ensure!(
        prover
            .verify(&proof, &expected, &changed_statement(statement))
            .is_err(),
        "PGL accepted a changed statement"
    );

    let timings = proof.timings();
    for (name, run) in ["Coord(1)", "Utxo(0)", "interleaving"]
        .into_iter()
        .zip(&timings.runs)
    {
        eprintln!(
            "LIVE_CREATE run backend=pgl pass={pass} coroutine={name} witness_ns={} ivc_ns={}",
            run.witness.as_nanos(),
            run.ivc.as_nanos()
        );
    }
    for ((name, bytes), (proving, verification)) in ["Coord(1)", "Utxo(0)", "interleaving"]
        .into_iter()
        .zip(&standalone_bytes)
        .zip(timings.standalone.iter().zip(&verify.standalone))
    {
        eprintln!(
            "LIVE_CREATE standalone backend=pgl pass={pass} coroutine={name} bytes={bytes} compression_ns={} verify_ns={}",
            proving.as_nanos(),
            verification.as_nanos()
        );
    }
    if let Some(setup) = &proof.setup {
        eprintln!(
            "LIVE_CREATE setup backend=pgl pass={pass} package_ns={} wasm_ns={} interleaving_ns={} key_ns={}",
            setup.packages.as_nanos(),
            setup.wasm.as_nanos(),
            setup.interleaving.as_nanos(),
            setup.compression_key.as_nanos()
        );
    }
    eprintln!(
        "LIVE_CREATE totals backend=pgl pass={pass} capture_ns={} sizing_ns={} prove_api_ns={} joint_path_ns={} setup_ns={} live_prepare_ns={} joint_compression_ns={} prepare_verification_ns={} first_verify_ns={} first_joint_verify_ns={} through_first_verify_ns={} roundtrip_ns={} full_verify_ns={} full_joint_verify_ns={} joint_bytes={joint_bytes} ledger_proof_bytes={ledger_bytes}",
        capture.as_nanos(),
        proof.sizing.as_nanos(),
        prove_wall.as_nanos(),
        proof.joint_wall.as_nanos(),
        proof.setup_wall.as_nanos(),
        proof.prepare.as_nanos(),
        timings.joint.as_nanos(),
        prepare.as_nanos(),
        first_verify.as_nanos(),
        verify.joint.as_nanos(),
        through_first_verify.as_nanos(),
        roundtrip.as_nanos(),
        full_verify.as_nanos(),
        full.joint.as_nanos()
    );
    identity(
        pass,
        "pgl",
        statement.clone(),
        proof.trace_roots()?,
        proof.commitment(statement)?,
    )
}

fn warm_repeats() -> anyhow::Result<usize> {
    match std::env::var_os("PGL_PROFILE_REPEATS") {
        Some(n) => Ok(n
            .to_str()
            .context("PGL_PROFILE_REPEATS must be a number")?
            .parse()?),
        None => Ok(1),
    }
}

fn await_warm_turn(i: usize) -> anyhow::Result<()> {
    if let Some(dir) = std::env::var_os("PGL_PROFILE_GATE_DIR") {
        let dir = std::path::Path::new(&dir);
        std::fs::write(dir.join(format!("{i}.ready")), [])?;
        let gate = dir.join(format!("{i}.go"));
        let wait = Instant::now();
        while !gate.exists() {
            ensure!(wait.elapsed().as_secs() < 600, "timed out on capture {i}");
            std::thread::sleep(std::time::Duration::from_millis(20));
        }
    }
    Ok(())
}

#[tokio::test]
#[ignore = "release timing of two fresh create captures with the same Nightstream prover"]
async fn benchmark_live_nightstream_create() -> anyhow::Result<()> {
    let started = Instant::now();
    let fixture = CreateFixture::new().await?;
    let engine = match std::env::var("PGL_NIGHTSTREAM_ENGINE").as_deref() {
        Ok("cpu") | Err(std::env::VarError::NotPresent) => ProofEngine::Optimized,
        Ok("metal") => ProofEngine::Metal,
        _ => anyhow::bail!("PGL_NIGHTSTREAM_ENGINE must be cpu or metal"),
    };
    eprintln!("LIVE_CREATE engine={engine:?}");
    let mut prover = TransactionProver::new(engine);
    let cold = nightstream_pass(&fixture, &mut prover, "cold", started).await?;
    for i in 1..=warm_repeats()? {
        await_warm_turn(i)?;
        let warm =
            nightstream_pass(&fixture, &mut prover, &format!("warm{i}"), Instant::now()).await?;
        ensure!(
            cold == warm,
            "cold and warm Nightstream create identities differ"
        );
    }
    Ok(())
}

fn package(name: &str) -> anyhow::Result<PathBuf> {
    std::env::var_os(name)
        .map(PathBuf::from)
        .with_context(|| format!("{name} must name a fixed circuit package directory"))
}

#[tokio::test]
#[ignore = "requires live circuit packages and the trusted WASM package emitter"]
async fn switch_wasm_profiles_on_one_prover() -> anyhow::Result<()> {
    let fixture = CreateFixture::new().await?;
    let mut prover = PglTransactionProver::new(live_packages()?)?;
    prover.configure_wasm_packages(
        package("PGL_LIVE_AUTOMATIC_DIR")?,
        package("PGL_LIVE_MEMORY_EMITTER")?,
    );
    let (store, call, _) = fixture.capture().await?;
    prover.set_wasm_profile(WasmProfile::Micro)?;
    let too_small = prove_pgl(&store, &call.execution, &mut prover, false)
        .err()
        .context("Micro unexpectedly fit the captured transaction")?;
    ensure!(
        too_small
            .to_string()
            .contains("exceeds the requested Micro profile"),
        "{too_small}"
    );

    for profile in [WasmProfile::Automatic, WasmProfile::Small] {
        prover.set_wasm_profile(profile)?;
        let proof = prove_pgl(&store, &call.execution, &mut prover, false)?;
        assert_eq!(
            proof.automatic_geometry().is_some(),
            profile == WasmProfile::Automatic
        );
        let sizes = proof.circuit_sizes()?;
        if profile == WasmProfile::Small {
            assert_eq!(sizes, [WasmSize::Small; 2]);
        }
        let expected = prepare_verification(&call.programs, sizes)?;
        prover.verify(&proof, &expected, &call.execution.transaction.statement)?;
    }
    Ok(())
}

#[tokio::test]
#[ignore = "release timing of two fresh create captures with the same PGL prover"]
async fn benchmark_live_pgl_create() -> anyhow::Result<()> {
    let started = Instant::now();
    let fixture = CreateFixture::new().await?;
    let packages = live_packages()?;
    let budget = std::env::var("PGL_TEST_KEY_BUDGET_BYTES")
        .ok()
        .map(|n| n.parse::<usize>())
        .transpose()?
        .unwrap_or(0);
    let mut prover = PglTransactionProver::with_commitment_key_budget(packages, budget)?;
    configure_wasm_profile(&mut prover)?;
    let cold = pgl_pass(&fixture, &mut prover, "cold", started, false).await?;
    for i in 1..=warm_repeats()? {
        await_warm_turn(i)?;
        let warm = pgl_pass(
            &fixture,
            &mut prover,
            &format!("warm{i}"),
            Instant::now(),
            false,
        )
        .await?;
        ensure!(cold == warm, "cold and warm PGL create identities differ");
    }
    if std::env::var_os("PGL_LIVE_STANDALONE").is_some() {
        let diagnostic =
            pgl_pass(&fixture, &mut prover, "diagnostic", Instant::now(), true).await?;
        ensure!(cold == diagnostic, "PGL diagnostic create identity differs");
    }
    Ok(())
}

// Locate a field in a definite-length CBOR array emitted by the real encoder.
fn cbor_item(bytes: &[u8], indices: &[usize]) -> anyhow::Result<std::ops::Range<usize>> {
    let mut decoder = minicbor::Decoder::new(bytes);
    for &index in indices {
        let length = decoder.array()?.context("expected definite array")?;
        ensure!((index as u64) < length, "CBOR field is absent");
        for _ in 0..index {
            decoder.skip()?;
        }
    }
    let start = decoder.position();
    decoder.skip()?;
    Ok(start..decoder.position())
}

async fn reject_changed_joint_claims(
    prover: &mut PglTransactionProver,
    transaction: &Transaction,
    fixture: &CreateFixture,
    automatic: bool,
) -> anyhow::Result<()> {
    let wire = &transaction.proof;
    let endpoint = cbor_item(wire, &[4, 2, 1, 3, 0])?;
    let changed_word = minicbor::decode::<u64>(&wire[endpoint.clone()])? ^ 1;
    let mut cases = vec![
        (endpoint, minicbor::to_vec(changed_word)?),
        (cbor_item(wire, &[4, 2, 1, 0])?, minicbor::to_vec(2u32)?),
        (cbor_item(wire, &[4, 0, 0, 3])?, minicbor::to_vec(2u8)?),
        (
            cbor_item(wire, &[4, 3])?,
            minicbor::to_vec(minicbor::bytes::ByteVec::from(Vec::<u8>::new()))?,
        ),
        (wire.len()..wire.len(), vec![0]),
    ];
    if automatic {
        let rows = cbor_item(wire, &[4, 5, 1])?;
        cases.push((rows, minicbor::to_vec(0u16)?));
    }
    let count = cases.len();
    for (range, replacement) in cases {
        let mut submitted = transaction.clone();
        let mut edited = wire.to_vec();
        edited.splice(range, replacement);
        submitted.proof = edited.into();
        ensure!(
            verify_pgl_transaction_proof(
                prover,
                &submitted,
                &fixture.client(),
                &fixture.engine,
                &fixture.wizer
            )
            .await
            .is_err(),
            "ledger accepted altered joint transaction"
        );
    }
    let label = if automatic {
        "PGL_AUTOMATIC_CHECKS"
    } else {
        "PGL_SMALL_CHECKS"
    };
    eprintln!("{label} altered_envelopes_rejected={count}");
    Ok(())
}

#[tokio::test]
#[ignore = "live Medium proof and ledger verifier"]
async fn piecewise_live_create_rejects_changed_boundaries_and_pieces() -> anyhow::Result<()> {
    let fixture = CreateFixture::new().await?;
    let budget = std::env::var("PGL_TEST_KEY_BUDGET_BYTES")
        .ok()
        .map(|v| v.parse::<usize>())
        .transpose()?
        .unwrap_or(8usize << 30);
    let mut prover = PglTransactionProver::with_commitment_key_budget(linked_packages()?, budget)?;
    let (store, call, mut transaction) = fixture.capture().await?;
    let statement = &call.execution.transaction.statement;
    let proof = prover.prove_pieces(&store.data().traces, &call.execution)?;
    let bytes = prover.prepared_key_bytes();
    let column_bytes = 17 * 2 * 63 * 8;
    ensure!(
        bytes == budget.min(7_769_805_120) / column_bytes * column_bytes,
        "unexpected prepared-key coverage {bytes}"
    );
    eprintln!("PIECE_KEYS [{bytes}]");
    let cold_identity = identity(
        "cold",
        "pgl-piecewise",
        statement.clone(),
        proof.logical().trace_roots()?,
        proof.logical().commitment(statement)?,
    )?;
    let expected = prepare_verification(&call.programs, proof.logical().circuit_sizes()?)?;
    prover.verify_pieces(&proof, &expected, statement)?;
    let contract = Sha256::digest(&fixture.wasm).into();
    attach_pgl_piecewise_proof(&mut transaction, contract, "create", statement, &proof)?;
    let wire = minicbor::to_vec(&transaction)?;
    let decoded: Transaction = minicbor::decode(&wire)?;
    if let Some(directory) = std::env::var_os("PGL_TEST_EXPORT_WIRE") {
        let directory = std::path::Path::new(&directory);
        std::fs::write(directory.join("create-transaction.cbor"), &wire)?;
        std::fs::write(directory.join("submitted-proof.cbor"), &decoded.proof)?;
    }
    eprintln!(
        "PIECEWISE_FORMAT version=1 ledger_bytes={} sha256={:x}",
        wire.len(),
        Sha256::digest(&wire)
    );
    verify_pgl_piecewise_transaction_proof(
        &mut prover,
        &decoded,
        &fixture.client(),
        &fixture.engine,
        &fixture.wizer,
    )
    .await?;
    ensure!(
        verify_pgl_transaction_proof(
            &mut prover,
            &decoded,
            &fixture.client(),
            &fixture.engine,
            &fixture.wizer
        )
        .await
        .is_err(),
        "v1 accepted a piecewise envelope"
    );
    let proof_field = &decoded.proof;
    let boundary_range = cbor_item(proof_field, &[4, 2])?;
    let [first, second]: [[u64; 4]; 2] = minicbor::decode(&proof_field[boundary_range.clone()])?;
    ensure!(first != second, "expected distinct boundaries");
    let joint_range = cbor_item(proof_field, &[4, 1, 3])?;
    let joint = minicbor::Decoder::new(&proof_field[joint_range.clone()]).bytes()?;
    let size = 17 * 64 * 8 + 4 * 8;
    ensure!(
        joint.starts_with(b"PGL") && joint.len() >= 5 + 2 * size,
        "unexpected joint proof"
    );
    let mut swapped = joint.to_vec();
    let (head, rest) = swapped[5..].split_at_mut(size);
    head.swap_with_slice(&mut rest[..size]);
    let mut missing = joint.to_vec();
    missing.drain(5..5 + size);
    let mut duplicated = joint.to_vec();
    duplicated.splice(5..5, joint[5..5 + size].iter().copied());
    let interleaving_steps = cbor_item(proof_field, &[4, 1, 2, 2, 0])?;
    ensure!(
        minicbor::decode::<u32>(&proof_field[interleaving_steps.clone()])? == 1,
        "fixture must have one fresh interleaving step"
    );
    let cases = [
        (
            "changed boundary",
            boundary_range.clone(),
            minicbor::to_vec([second, second])?,
        ),
        (
            "swapped boundaries",
            boundary_range.clone(),
            minicbor::to_vec([second, first])?,
        ),
        (
            "omitted boundary",
            boundary_range.clone(),
            minicbor::to_vec([first])?,
        ),
        (
            "duplicate boundary",
            boundary_range,
            minicbor::to_vec([first, second, first])?,
        ),
        (
            "swapped pieces",
            joint_range.clone(),
            minicbor::to_vec(minicbor::bytes::ByteVec::from(swapped))?,
        ),
        (
            "omitted piece",
            joint_range.clone(),
            minicbor::to_vec(minicbor::bytes::ByteVec::from(missing))?,
        ),
        (
            "duplicate piece",
            joint_range,
            minicbor::to_vec(minicbor::bytes::ByteVec::from(duplicated))?,
        ),
        (
            "unknown version",
            cbor_item(proof_field, &[4, 0])?,
            minicbor::to_vec(2u8)?,
        ),
        (
            "multi-step interleaving",
            interleaving_steps,
            minicbor::to_vec(2u32)?,
        ),
        (
            "extra interleaving segment",
            cbor_item(proof_field, &[4, 1, 2, 2, 1])?,
            minicbor::to_vec(2u64)?,
        ),
        (
            "noncanonical midpoint",
            cbor_item(proof_field, &[4, 2, 0, 0])?,
            minicbor::to_vec(u64::MAX)?,
        ),
        (
            "extra standalone argument",
            cbor_item(proof_field, &[4, 1, 4])?,
            vec![0x81, 0x40],
        ),
        (
            "trailing proof field bytes",
            proof_field.len()..proof_field.len(),
            vec![0],
        ),
    ];
    for (name, range, replacement) in cases {
        let mut candidate = decoded.clone();
        let mut encoded = candidate.proof.to_vec();
        encoded.splice(range, replacement);
        candidate.proof = encoded.into();
        ensure!(
            verify_pgl_piecewise_transaction_proof(
                &mut prover,
                &candidate,
                &fixture.client(),
                &fixture.engine,
                &fixture.wizer
            )
            .await
            .is_err(),
            "ledger accepted {name}"
        );
    }
    eprintln!(
        "LINKED_WIRE_CHECKS original_verified=true altered_envelopes_rejected=6 altered_boundaries_and_pieces_rejected=7"
    );
    for i in 1..=warm_repeats()? {
        await_warm_turn(i)?;
        let wall = Instant::now();
        let started = wall;
        let (warm_store, warm_call, mut warm_tx) = fixture.capture().await?;
        let capture = started.elapsed();
        ensure!(
            call.execution.traces == warm_call.execution.traces,
            "cold and warm WASM traces differ"
        );
        ensure!(
            call.execution.transaction.trace == warm_call.execution.transaction.trace,
            "cold and warm interleaving traces differ"
        );
        let warm_statement = &warm_call.execution.transaction.statement;
        let started = Instant::now();
        let warm = prover.prove_pieces(&warm_store.data().traces, &warm_call.execution)?;
        let prove = started.elapsed();
        let expected = prepare_verification(&warm_call.programs, warm.logical().circuit_sizes()?)?;
        let started = Instant::now();
        prover.verify_pieces(&warm, &expected, warm_statement)?;
        let first_verify = started.elapsed();
        let through_first = wall.elapsed();
        let warm_identity = identity(
            &format!("warm{i}"),
            "pgl-piecewise",
            warm_statement.clone(),
            warm.logical().trace_roots()?,
            warm.logical().commitment(warm_statement)?,
        )?;
        ensure!(
            cold_identity == warm_identity,
            "cold and warm create identities differ"
        );
        ensure!(
            prover
                .verify_pieces(&warm, &expected, &changed_statement(warm_statement))
                .is_err(),
            "accepted altered transaction statement"
        );
        attach_pgl_piecewise_proof(&mut warm_tx, contract, "create", warm_statement, &warm)?;
        let wire = minicbor::to_vec(&warm_tx)?;
        let decoded: Transaction = minicbor::decode(&wire)?;
        let full = Instant::now();
        verify_pgl_piecewise_transaction_proof(
            &mut prover,
            &decoded,
            &fixture.client(),
            &fixture.engine,
            &fixture.wizer,
        )
        .await?;
        let full_verify = full.elapsed();
        eprintln!(
            "LIVE_CREATE totals backend=pgl-piecewise pass=warm{i} capture_ns={} prove_api_ns={} joint_compression_ns={} through_first_verify_ns={} first_verify_ns={} full_verify_ns={}",
            capture.as_nanos(),
            prove.as_nanos(),
            warm.logical().timings().joint.as_nanos(),
            through_first.as_nanos(),
            first_verify.as_nanos(),
            full_verify.as_nanos()
        );
        eprintln!(
            "PIECEWISE_WARM capture_ns={} prove_ns={} verify_and_ledger_ns={} joint_ns={} ledger_bytes={} sha256={:x}",
            capture.as_nanos(),
            prove.as_nanos(),
            started.elapsed().as_nanos(),
            warm.logical().timings().joint.as_nanos(),
            wire.len(),
            Sha256::digest(&wire)
        );
    }
    Ok(())
}

fn configure_wasm_profile(prover: &mut PglTransactionProver) -> anyhow::Result<()> {
    let cache = std::env::var_os("PGL_LIVE_AUTOMATIC_DIR");
    if let Some(dir) = &cache {
        prover.configure_wasm_packages(dir.into(), package("PGL_LIVE_MEMORY_EMITTER")?);
    }
    match std::env::var("PGL_LIVE_WASM_PROFILE").as_deref() {
        Ok("automatic") => prover.set_wasm_profile(WasmProfile::Automatic)?,
        Ok("small") => prover.set_wasm_profile(WasmProfile::Small)?,
        Err(std::env::VarError::NotPresent) if cache.is_some() => {
            prover.set_wasm_profile(WasmProfile::Automatic)?
        }
        Err(std::env::VarError::NotPresent) => (),
        other => anyhow::bail!("unknown live benchmark WASM profile: {other:?}"),
    }
    Ok(())
}

fn live_packages() -> anyhow::Result<PglPackages> {
    Ok(PglPackages {
        fprime: package("PGL_LIVE_FPRIME")?,
        wasm: [
            (WasmSize::Micro, "PGL_LIVE_MICRO"),
            (WasmSize::Small, "PGL_LIVE_SMALL"),
            (WasmSize::Medium, "PGL_LIVE_MEDIUM"),
            (WasmSize::Large, "PGL_LIVE_LARGE"),
        ]
        .into_iter()
        .filter_map(|(size, var)| std::env::var_os(var).map(|path| (size, PathBuf::from(path))))
        .collect(),
        interleaving: package("PGL_LIVE_INTERLEAVING")?,
    })
}

fn linked_packages() -> anyhow::Result<PglPackages> {
    Ok(PglPackages {
        fprime: package("PGL_LIVE_FPRIME")?,
        wasm: [(WasmSize::Medium, package("PGL_LIVE_MEDIUM")?)]
            .into_iter()
            .collect(),
        interleaving: package("PGL_LIVE_INTERLEAVING")?,
    })
}

#[tokio::test]
#[ignore = "verify a saved live joint proof with a fresh ledger verifier"]
async fn verify_exported_joint_create() -> anyhow::Result<()> {
    let fixture = CreateFixture::new().await?;
    let mut verifier = PglTransactionProver::new(live_packages()?)?;
    configure_wasm_profile(&mut verifier)?;
    let wire = std::fs::read(package("PGL_TEST_TRANSACTION")?)?;
    let mut decoder = minicbor::Decoder::new(&wire);
    let tx: Transaction = decoder.decode()?;
    ensure!(
        decoder.position() == wire.len(),
        "trailing ledger transaction bytes"
    );
    verify_pgl_transaction_proof(
        &mut verifier,
        &tx,
        &fixture.client(),
        &fixture.engine,
        &fixture.wizer,
    )
    .await?;
    ensure!(
        verifier.prepared_key_bytes() == 0,
        "verifier retained a prover commitment key"
    );
    if std::env::var_os("PGL_LIVE_AUTOMATIC_DIR").is_some() {
        let mut altered = tx.clone();
        let mut proof = altered.proof.to_vec();
        let table_index = cbor_item(&proof, &[4, 5, 0, 10])?;
        let bits = minicbor::decode::<u8>(&proof[table_index.clone()])?;
        proof.splice(table_index, minicbor::to_vec(bits + 1)?);
        altered.proof = proof.into();
        ensure!(
            verify_pgl_transaction_proof(
                &mut verifier,
                &altered,
                &fixture.client(),
                &fixture.engine,
                &fixture.wizer
            )
            .await
            .is_err(),
            "ledger accepted a proof under another automatic circuit"
        );
        reject_reprofiled_source(&fixture, &mut verifier, &tx).await?;
        eprintln!("PGL_AUTOMATIC_CHECKS altered_circuit_and_source_rejected=2");
    }
    eprintln!(
        "JOINT_INDEPENDENT_VERIFY total_bytes={} submitted_bytes={} transaction_sha256={:x} prepared_key_bytes=0",
        wire.len(),
        tx.proof.len(),
        Sha256::digest(&wire)
    );
    Ok(())
}

#[tokio::test]
#[ignore = "verify a saved live create with a fresh ledger verifier"]
async fn verify_exported_linked_create() -> anyhow::Result<()> {
    let fixture = CreateFixture::new().await?;
    let mut verifier = PglTransactionProver::new(linked_packages()?)?;
    let wire = std::fs::read(package("PGL_TEST_TRANSACTION")?)?;
    let mut decoder = minicbor::Decoder::new(&wire);
    let tx: Transaction = decoder.decode()?;
    ensure!(
        decoder.position() == wire.len(),
        "trailing ledger transaction bytes"
    );
    let first = Instant::now();
    verify_pgl_piecewise_transaction_proof(
        &mut verifier,
        &tx,
        &fixture.client(),
        &fixture.engine,
        &fixture.wizer,
    )
    .await?;
    let cold = first.elapsed();
    let warm = Instant::now();
    verify_pgl_piecewise_transaction_proof(
        &mut verifier,
        &tx,
        &fixture.client(),
        &fixture.engine,
        &fixture.wizer,
    )
    .await?;
    let warm = warm.elapsed();
    ensure!(
        verifier.prepared_key_bytes() == 0,
        "verifier retained a prover commitment key"
    );
    eprintln!(
        "LINKED_INDEPENDENT_VERIFY total_bytes={} submitted_bytes={} transaction_sha256={:x} cold_ns={} warm_ns={} prepared_key_bytes=0",
        wire.len(),
        tx.proof.len(),
        Sha256::digest(&wire),
        cold.as_nanos(),
        warm.as_nanos()
    );
    Ok(())
}

async fn reject_reprofiled_source(
    fixture: &CreateFixture,
    prover: &mut PglTransactionProver,
    transaction: &Transaction,
) -> anyhow::Result<()> {
    use nightstream::PrimeField64;

    let (store, _, _) = fixture.capture().await?;
    let (_, captured) = store
        .data()
        .traces
        .instances()?
        .next()
        .context("missing first WASM capture")?;
    let artifacts = captured.artifacts();
    let mut preload = neo_wasm::preload_from_program_artifacts(artifacts);
    neo_wasm::memory_semantics::preload_host_event_tables(
        &mut preload,
        &artifacts.host_event_bindings,
        artifacts,
    );
    let app = WasmSize::Medium.application()?;
    let digest = app
        .program(&preload)?
        .d_init()
        .map(|word| word.as_canonical_u64());
    let mut edited = transaction.proof.to_vec();
    let tag_range = cbor_item(&edited, &[4, 0, 0, 3])?;
    let digest_range = cbor_item(&edited, &[4, 0, 0, 1])?;
    edited.splice(tag_range, minicbor::to_vec(2u8)?);
    edited.splice(digest_range, minicbor::to_vec(digest)?);
    let mut submitted = transaction.clone();
    submitted.proof = edited.into();
    let error = verify_pgl_transaction_proof(
        prover,
        &submitted,
        &fixture.client(),
        &fixture.engine,
        &fixture.wizer,
    )
    .await
    .err()
    .context("ledger accepted a reprofiled source with its recomputed program digest")?;
    ensure!(
        format!("{error:#}").contains("noncanonical source profile"),
        "reprofiled source rejected for an unexpected reason: {error:#}"
    );
    Ok(())
}

#[path = "reference.rs"]
mod reference;
