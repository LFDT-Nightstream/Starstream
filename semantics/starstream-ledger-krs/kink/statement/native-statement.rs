use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::path::Path;

use anyhow::{Context, ensure};
use starstream_compiler::{ModuleGraph, TypecheckOptions, typecheck_modules};
use starstream_types::{FileSystem, MemoryFs};

use bytes::Bytes;
use sha2::{Digest as _, Sha256};
use starstream_proving_runtime::{MethodHash, TransactionStatement, coordination_script_identity};
use wasmtime::component::Val;
use wasmtime::{Engine, Store};
use wasmtime_wizer::Wizer;

use crate::client::CoordinationScriptArg;
use crate::client::runtime::{
    Client, CompiledContract, Contract, Ctx, ProofEngine, TracedCall, JointTransactionProver,
    call_coordination_script, compile_contract, verify_joint_transaction_proof,
};
use crate::{Transaction, TransactionInput, TransactionOutput};

use super::storage_root;

#[derive(Default)]
struct StatementFixture {
    artifacts: HashMap<[u8; 32], Bytes>,
    inputs: BTreeMap<TransactionInput, TransactionOutput>,
}

impl Client for StatementFixture {
    async fn get_contract(&self, digest: [u8; 32]) -> anyhow::Result<Bytes> {
        self.artifacts
            .get(&digest)
            .cloned()
            .context("fixture contract")
    }

    async fn get_input_utxo(&self, input: &TransactionInput) -> anyhow::Result<TransactionOutput> {
        self.inputs.get(input).cloned().context("fixture input")
    }
}

struct Handoff {
    fixture: StatementFixture,
    engine: Engine,
    wizer: Wizer,
    contract: CompiledContract,
    bytes: Bytes,
    digest: [u8; 32],
    references: [TransactionInput; 2],
    imports: HashMap<[u8; 32], Contract>,
}

async fn prepare_handoff() -> anyhow::Result<Handoff> {
    let sources = std::env::var("STARSTREAM_LEDGER_STATEMENT_FIXTURES")?;
    let workspace = Path::new("/fixture");
    let mut files = MemoryFs::new();
    for name in ["root.star", "callee.star", "helper.star"] {
        files.insert(
            workspace.join(name),
            std::fs::read(Path::new(&sources).join(name))?,
        );
    }
    let graph = ModuleGraph::from_workspace(&mut FileSystem::with_vfs(files), workspace)
        .map_err(|errors| anyhow::anyhow!("{errors:?}"))?;
    let entry = graph
        .find_by_path(&workspace.join("root.star"))
        .context("root entry")?;
    let checked = typecheck_modules(&graph, TypecheckOptions::default())
        .map_err(|failure| anyhow::anyhow!("{:?}", failure.errors))?;
    let mut fixture = StatementFixture::default();
    let mut root = None;
    for id in checked.contract_entries() {
        let compiled = starstream_to_wasm::compile_contract(&checked, id);
        ensure!(compiled.errors.is_empty(), "{:?}", compiled.errors);
        let component = compiled
            .to_component()
            .map_err(|error| anyhow::anyhow!("{error:#}"))?;
        let bytes = Bytes::copy_from_slice(&component);
        if id == entry {
            root = Some(bytes);
        } else {
            fixture
                .artifacts
                .insert(Sha256::digest(&bytes).into(), bytes);
        }
    }
    let bytes = root.context("root Wasm")?;
    let digest: [u8; 32] = Sha256::digest(&bytes).into();
    fixture.artifacts.insert(digest, bytes.clone());
    let mut config = wasmtime::Config::default();
    crate::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let wizer = Wizer::new();
    let mut imports = HashMap::new();
    let contract = compile_contract(&fixture, &engine, &wizer, &bytes, None, &mut imports).await?;
    let setup = contract.get_coordination_script("setup")?;
    let references = [TransactionInput::genesis(0), TransactionInput::genesis(1)];
    for (reference, count) in references.iter().zip([20_i64, 40_i64]) {
        let (tx, _) = call_coordination_script(
            &mut Store::new(&engine, Ctx::default()),
            &fixture,
            &wizer,
            &contract,
            &bytes,
            &setup,
            &mut imports,
            vec![Val::S64(count).into()],
            &mut [],
            &mut Vec::new(),
            None,
        )
        .await?;
        let [snapshot] = <[TransactionOutput; 1]>::try_from(tx.outputs)
            .map_err(|_| anyhow::anyhow!("expected one setup output"))?;
        fixture.inputs.insert(reference.clone(), snapshot);
    }

    Ok(Handoff {
        fixture,
        engine,
        wizer,
        contract,
        bytes,
        digest,
        references,
        imports,
    })
}

impl Handoff {
    async fn run(
        &mut self,
        seed: i64,
        prover: Option<&mut JointTransactionProver>,
    ) -> anyhow::Result<(Transaction, TracedCall)> {
        let mut arguments = vec![Val::S64(seed).into()];
        arguments.extend(
            self.references
                .iter()
                .cloned()
                .map(CoordinationScriptArg::Utxo),
        );
        let (transaction, traced) = call_coordination_script(
            &mut Store::new(&self.engine, Ctx::default()),
            &self.fixture,
            &self.wizer,
            &self.contract,
            &self.bytes,
            &self.contract.get_coordination_script("run")?,
            &mut self.imports,
            arguments,
            &mut [],
            &mut Vec::new(),
            prover,
        )
        .await?;
        Ok((transaction, traced?))
    }
}

#[tokio::test]
async fn declared_two_utxo_statements_before_proving() -> anyhow::Result<()> {
    let mut handoff = prepare_handoff().await?;
    let mut observations = Vec::new();
    for seed in [7_i64, 8] {
        let (transaction, traced) = handoff.run(seed, None).await?;
        let statement = traced.execution.transaction.statement;
        let Handoff {
            contract,
            digest,
            references,
            fixture,
            ..
        } = &handoff;
        assert!(transaction.proof.is_empty() && traced.proof_timings.is_none());
        assert_eq!(
            statement.entry.script,
            coordination_script_identity(&contract.instrumented, digest, "run")?
        );
        assert_eq!(statement.signers, transaction.required_signers);
        assert!(statement.input_tokens.is_empty() && statement.output_tokens.is_empty());
        assert_eq!(transaction.inputs.as_slice(), references);
        assert_eq!(statement.inputs.len(), 2);
        println!(
            "fixture {seed} entry {:?} {:?} contract {}",
            statement.entry.script.0,
            statement.entry.arguments.0,
            hex::encode(digest)
        );
        for (reference, input) in transaction.inputs.iter().zip(&statement.inputs) {
            let snapshot = fixture.inputs.get(reference).context("loaded input")?;
            assert_eq!(&snapshot.contract, digest);
            assert_eq!(&*snapshot.instance, "counter");
            assert_eq!(input.storage, storage_root(contract, snapshot)?);
            let methods: Vec<_> = snapshot
                .methods
                .iter()
                .map(|&(a, b, c, d)| MethodHash::from_u64_words([a, b, c, d]))
                .collect();
            assert_eq!(input.methods, methods);
            println!(
                "fixture {seed} input {} {} {:?} {:?}",
                reference.index,
                hex::encode(&snapshot.storage),
                input.storage.0,
                methods.iter().map(|m| m.0).collect::<Vec<_>>()
            );
        }
        assert_eq!(statement.outputs.len(), transaction.outputs.len());
        let [output] = transaction.outputs.as_slice() else {
            anyhow::bail!("expected one survivor");
        };
        let [declared] = statement.outputs.as_slice() else {
            anyhow::bail!("expected one statement output");
        };
        assert_eq!(output.input, Some(declared.utxo));
        let previous = fixture
            .inputs
            .get(&references[declared.utxo as usize])
            .context("continued input")?;
        assert_eq!(output.contract, previous.contract);
        assert_eq!(output.instance, previous.instance);
        assert_eq!(declared.storage, storage_root(contract, output)?);
        let methods: BTreeSet<_> = output
            .methods
            .iter()
            .map(|&(a, b, c, d)| MethodHash::from_u64_words([a, b, c, d]).0)
            .collect();
        assert_eq!(
            declared
                .methods
                .iter()
                .map(|m| m.0)
                .collect::<BTreeSet<_>>(),
            methods
        );
        println!(
            "fixture {seed} output {} {} {:?} {:?}",
            declared.utxo,
            hex::encode(&output.storage),
            declared.storage.0,
            declared.methods.iter().map(|m| m.0).collect::<Vec<_>>()
        );
        for event in &transaction.events {
            println!(
                "fixture {seed} event {} {} {}",
                event.abi_name,
                event.name,
                hex::encode(&event.params)
            );
        }
        observations.push((transaction, statement));
    }
    let [(original, declaration), (alternate, alternate_declaration)] = observations.as_slice()
    else {
        anyhow::bail!("expected the two handoff declarations");
    };
    changed_output(
        &handoff.contract,
        original,
        declaration,
        alternate,
        alternate_declaration,
    )?;
    Ok(())
}

fn changed_output(
    contract: &CompiledContract,
    original: &Transaction,
    declaration: &TransactionStatement,
    alternate: &Transaction,
    alternate_declaration: &TransactionStatement,
) -> anyhow::Result<Transaction> {
    let [previous] = original.outputs.as_slice() else {
        anyhow::bail!("expected one original survivor");
    };
    let [replacement] = alternate.outputs.as_slice() else {
        anyhow::bail!("expected one alternate survivor");
    };
    assert_eq!(previous.contract, replacement.contract);
    assert_eq!(previous.instance, replacement.instance);
    assert_eq!(
        storage_root(contract, previous)?,
        declaration.outputs[0].storage
    );
    let mut changed = original.clone();
    changed.outputs[0].storage = replacement.storage.clone();
    let commitment = storage_root(contract, &changed.outputs[0])?;
    assert_eq!(commitment, alternate_declaration.outputs[0].storage);
    assert_ne!(commitment, declaration.outputs[0].storage);
    Ok(changed)
}

#[tokio::test]
#[ignore = "CI-only Nebula proof round trip"]
async fn two_utxo_handoff_proof_rejects_changed_output_storage() -> anyhow::Result<()> {
    let mut handoff = prepare_handoff().await?;
    let (original, observed) = handoff.run(7, None).await?;
    let (alternate, alternate_observed) = handoff.run(8, None).await?;
    let expected = observed.execution.transaction.statement;
    let alternate_statement = alternate_observed.execution.transaction.statement;

    let mut prover = JointTransactionProver::new(ProofEngine::Optimized);
    let (proven, traced) = handoff.run(7, Some(&mut prover)).await?;
    assert_eq!(traced.execution.transaction.statement, expected);
    assert!(!proven.proof.is_empty() && traced.proof_timings.is_some());
    assert_eq!(proven.inputs, original.inputs);
    assert_eq!(proven.outputs, original.outputs);
    assert_eq!(proven.events, original.events);
    assert_eq!(proven.required_signers, original.required_signers);

    verify_joint_transaction_proof(
        &mut prover,
        &proven,
        &handoff.fixture,
        &handoff.engine,
        &handoff.wizer,
    )
    .await?;
    let changed = changed_output(
        &handoff.contract,
        &proven,
        &expected,
        &alternate,
        &alternate_statement,
    )?;
    assert!(
        verify_joint_transaction_proof(
            &mut prover,
            &changed,
            &handoff.fixture,
            &handoff.engine,
            &handoff.wizer
        )
        .await
        .is_err(),
        "the same proof must reject the changed output commitment",
    );
    Ok(())
}
