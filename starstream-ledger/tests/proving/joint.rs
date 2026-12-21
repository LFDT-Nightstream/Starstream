//! Joint proofs of the authorized amount transactions, from the contract to the ledger's verifier.

use std::path::Path;
use std::process::Command;
use std::time::Instant;

use minicbor::bytes::ByteVec;
use starstream_ledger::client::runtime::{
    CompiledContract, JointTransactionProver, attach_joint_proof, attach_proof, prove, prove_joint,
    verify_joint_transaction_proof,
};

use super::*;

struct Fixture {
    engine: Engine,
    contract: CompiledContract,
    wasm: Vec<u8>,
}

impl Fixture {
    async fn new() -> anyhow::Result<Self> {
        let wasm = authorized_amount_contract()?;
        let engine = engine()?;
        let contract = compile_contract(
            &TestClient(None),
            &engine,
            &Wizer::new(),
            &wasm,
            &Sha256::digest(&wasm).into(),
            &mut HashMap::new(),
        )
        .await?;
        Ok(Self {
            engine,
            contract,
            wasm,
        })
    }

    async fn capture(
        &self,
        script: &str,
        previous: Option<&Transaction>,
    ) -> anyhow::Result<(Store<Ctx>, TracedCall, Transaction)> {
        let mut store = Store::new(&self.engine, Ctx::default());
        let arguments = previous
            .map(|previous| anyhow::Ok(TransactionInput::new(previous.digest()?, 0).into()))
            .into_iter()
            .collect::<Result<_, _>>()?;
        let (transaction, call) = call_coordination_script(
            &mut store,
            &self.ledger(previous),
            &Wizer::new(),
            &self.contract,
            &self.wasm,
            &self.contract.get_coordination_script(script)?,
            &mut HashMap::new(),
            arguments,
            BTreeMap::default(),
            &mut [],
            &mut vec![],
            None,
        )
        .await?;
        Ok((store, call?, transaction))
    }

    async fn prove(
        &self,
        prover: &mut JointTransactionProver,
        script: &str,
        previous: Option<&Transaction>,
    ) -> anyhow::Result<Transaction> {
        let (store, call, mut transaction) = self.capture(script, previous).await?;
        let started = Instant::now();
        let proof = prove_joint(&store, &call.execution, prover)?;
        eprintln!("joint {script}: {:?}", started.elapsed());
        attach_joint_proof(
            &mut transaction,
            Sha256::digest(&self.wasm).into(),
            script,
            &call.execution.transaction.statement,
            &proof,
        )?;
        eprintln!("{} transaction proof bytes", transaction.proof.len());
        Ok(transaction)
    }

    fn ledger<'a>(&'a self, previous: Option<&'a Transaction>) -> ProofFixture<'a> {
        ProofFixture {
            wasm: &self.wasm,
            previous,
        }
    }
}

fn engine() -> anyhow::Result<Engine> {
    let mut config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut config);
    Ok(Engine::new(&config)?)
}

async fn verify(
    prover: &mut JointTransactionProver,
    wasm: &[u8],
    transaction: &Transaction,
    previous: Option<&Transaction>,
) -> anyhow::Result<()> {
    let ledger = ProofFixture { wasm, previous };
    verify_joint_transaction_proof(prover, transaction, &ledger, &engine()?, &Wizer::new()).await
}

/// The contract, the create transaction and the spend transaction.
const SAVED: &str = "joint-transactions.cbor";

/// The test starts itself again in a directory that holds [`SAVED`], where it only verifies.
#[tokio::test]
#[ignore = "joint Nightstream proofs; run with --release -- --ignored --nocapture"]
async fn transactions_prove_jointly_and_verify_in_a_fresh_process() -> anyhow::Result<()> {
    if Path::new(SAVED).exists() {
        let [wasm, created, spent]: [ByteVec; 3] = minicbor::decode(&std::fs::read(SAVED)?)?;
        let created: Transaction = minicbor::decode(&created)?;
        let spent: Transaction = minicbor::decode(&spent)?;
        let mut verifier = JointTransactionProver::default();
        verify(&mut verifier, &wasm, &created, None).await?;
        verify(&mut verifier, &wasm, &spent, Some(&created)).await?;
        eprintln!(
            "verified both transactions in process {}",
            std::process::id()
        );
        return Ok(());
    }

    let fixture = Fixture::new().await?;
    let mut prover = JointTransactionProver::default();
    let created = fixture.prove(&mut prover, "create", None).await?;
    verify(&mut prover, &fixture.wasm, &created, None).await?;
    let spent = fixture.prove(&mut prover, "spend", Some(&created)).await?;
    verify(&mut prover, &fixture.wasm, &spent, Some(&created)).await?;

    type Edit = fn(&mut TransactionOutput);
    let edits: [(&str, Edit); 2] = [
        ("input storage", |output| output.storage[0] ^= 1),
        ("input methods", |output| output.methods.clear()),
    ];
    for (name, edit) in edits {
        let mut previous = created.clone();
        edit(&mut previous.outputs[0]);
        let mut changed = spent.clone();
        changed.inputs[0] = TransactionInput::new(previous.digest()?, 0);
        verify(&mut prover, &fixture.wasm, &changed, Some(&previous))
            .await
            .expect_err(name);
    }

    let directory = Path::new(env!("CARGO_TARGET_TMPDIR")).join("joint-transactions");
    std::fs::create_dir_all(&directory)?;
    let saved = [
        fixture.wasm,
        minicbor::to_vec(&created)?,
        minicbor::to_vec(&spent)?,
    ];
    std::fs::write(
        directory.join(SAVED),
        minicbor::to_vec(saved.map(ByteVec::from))?,
    )?;
    let status = Command::new(std::env::current_exe()?)
        .current_dir(&directory)
        .args(["--ignored", "--exact", "--nocapture"])
        .arg("joint::transactions_prove_jointly_and_verify_in_a_fresh_process")
        .status()?;
    ensure!(status.success(), "the fresh process rejected a transaction");
    Ok(std::fs::remove_dir_all(directory)?)
}

#[tokio::test]
#[ignore = "joint and independent Nightstream proofs; run with --release -- --ignored --nocapture"]
async fn one_transaction_proves_in_both_modes_and_neither_verifier_takes_the_other()
-> anyhow::Result<()> {
    let fixture = Fixture::new().await?;
    let mut joint = JointTransactionProver::default();
    let mut independent = TransactionProver::new(ProofEngine::Optimized);

    let joint_transaction = fixture.prove(&mut joint, "create", None).await?;
    let repeated = fixture.prove(&mut joint, "create", None).await?;
    assert!(
        joint_transaction == repeated,
        "joint proofs are reproducible"
    );

    let (store, call, mut independent_transaction) = fixture.capture("create", None).await?;
    for _ in 0..2 {
        let started = Instant::now();
        let (proof, _) = prove(&store, &call.execution, &mut independent)?;
        eprintln!("independent create: {:?}", started.elapsed());
        attach_proof(
            &mut independent_transaction,
            Sha256::digest(&fixture.wasm).into(),
            "create",
            &call.execution.transaction.statement,
            &proof,
        )?;
    }
    eprintln!(
        "{} transaction proof bytes",
        independent_transaction.proof.len()
    );

    let ledger = fixture.ledger(None);
    let (engine, wizer) = (&fixture.engine, &Wizer::new());
    verify_transaction_proof(
        &mut independent,
        &independent_transaction,
        &ledger,
        engine,
        wizer,
    )
    .await?;
    verify_joint_transaction_proof(&mut joint, &joint_transaction, &ledger, engine, wizer).await?;
    verify_transaction_proof(&mut independent, &joint_transaction, &ledger, engine, wizer)
        .await
        .expect_err("a joint proof offered as independent proofs");
    verify_joint_transaction_proof(&mut joint, &independent_transaction, &ledger, engine, wizer)
        .await
        .expect_err("independent proofs offered as a joint proof");
    Ok(())
}
