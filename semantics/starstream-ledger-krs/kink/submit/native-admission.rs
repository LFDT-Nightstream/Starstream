//! Decoded admission oracle for the ordered-input submission cases.

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::sync::atomic::Ordering;

use bytes::{Bytes, BytesMut};
use ed25519_dalek::SigningKey;
use futures::stream;
use sha2::{Digest as _, Sha256};

use super::{Ledger, OutputRef, TransactionPostError};
use crate::client::runtime::{Client, Ctx, call_coordination_script, compile_contract};
use crate::client::{CoordinationScriptArg, build_transaction_envelope};
use crate::wrpc::bindings::starstream::ledger::types;
use crate::{CardanoCtx, Transaction, TransactionInput, TransactionOutput};
use wasmtime::{Store, component::Val};
use wasmtime_wizer::Wizer;

#[allow(dead_code)]
#[path = "../../../../starstream-runtime/tests/common/mod.rs"]
mod runtime_fixture;

fn output(instance: &str, storage: u8, input: Option<u32>) -> TransactionOutput {
    TransactionOutput {
        contract: [0xaa; 32],
        instance: instance.into(),
        methods: Default::default(),
        storage: [storage].into(),
        state: Vec::new(),
        input,
        tokens: Vec::default(),
    }
}

#[tokio::test]
async fn ordered_input_lineage_and_duplicate_continuation() -> anyhow::Result<()> {
    let mut engine_config = wasmtime::Config::new();
    crate::server::configure_wasmtime(&mut engine_config);
    let engine = wasmtime::Engine::new(&engine_config)?;
    let key = SigningKey::from_bytes(&[0x42; 32]);
    let signer = key.verifying_key();
    let setup_outputs = [output("first", 0x10, None), output("second", 0x20, None)];
    let setup_transaction = Transaction {
        inputs: Vec::default(),
        outputs: setup_outputs.to_vec(),
        events: Vec::default(),
        proof: Box::default(),
        nonces: BTreeMap::from([(signer.to_bytes(), 1)]),
        required_signers: BTreeSet::default(),
    };
    let setup = setup_transaction.digest()?;
    println!("setup digest: {}", hex::encode(setup));
    let envelope = build_transaction_envelope(key, "fixture", setup_transaction)?;
    let ledger = Ledger::new(
        engine,
        1,
        1_000_000,
        "fixture",
        signer,
        stream::iter([Ok(vec![Bytes::from(envelope)])]),
        CardanoCtx::default(),
    )
    .await?;
    let first = OutputRef {
        transaction: setup,
        index: 0,
    };
    let second = OutputRef {
        transaction: setup,
        index: 1,
    };
    let transaction = Transaction {
        inputs: vec![
            TransactionInput::new(setup, 1),
            TransactionInput::new(setup, 0),
        ],
        outputs: vec![
            output("first", 0x11, Some(1)),
            output("fresh", 0x30, None),
            output("second", 0x21, Some(0)),
        ],
        events: Vec::new(),
        proof: Box::default(),
        nonces: BTreeMap::from([(signer.to_bytes(), 2)]),
        required_signers: Default::default(),
    };
    let mut duplicate = transaction.clone();
    duplicate.outputs[2] = output("first", 0x12, Some(1));
    println!(
        "duplicate-continuation digest: {}",
        hex::encode(duplicate.digest()?)
    );

    let error = ledger
        .handle_transaction_post(Bytes::new(), vec![signer], duplicate)
        .await
        .expect_err("only one output may continue an input");
    assert!(matches!(
        error,
        TransactionPostError::OutputInputDuplicate(1)
    ));
    assert_eq!(
        ledger.accounts.read().await[&signer]
            .last_nonce
            .load(Ordering::Relaxed),
        1
    );
    assert_eq!(ledger.blocks.read().await.len(), 1);
    assert_eq!(
        *ledger.coroutines.read().await,
        HashMap::from([(first, first), (second, second)])
    );
    {
        let transactions = ledger.transactions.read().await;
        assert_eq!(transactions.len(), 1);
        let outputs = &transactions[&setup].outputs;
        for (index, (root, original)) in [(first, &setup_outputs[0]), (second, &setup_outputs[1])]
            .into_iter()
            .enumerate()
        {
            let live = outputs[index].as_ref().expect("setup output remains live");
            assert_eq!(live.coroutine, root);
            assert_eq!(live.output.as_ref(), original);
        }
    }

    let digest = transaction.digest()?;
    println!("ordered-continuations digest: {}", hex::encode(digest));
    let response = ledger
        .handle_transaction_post(Bytes::new(), vec![signer], transaction.clone())
        .await?;
    assert_eq!(response.status(), http::StatusCode::CREATED);
    let tip = |index| OutputRef {
        transaction: digest,
        index,
    };
    assert_eq!(
        *ledger.coroutines.read().await,
        HashMap::from([(first, tip(0)), (tip(1), tip(1)), (second, tip(2))])
    );
    let transactions = ledger.transactions.read().await;
    assert!(transactions[&setup].outputs.iter().all(Option::is_none));
    let outputs = &transactions[&digest].outputs;
    assert_eq!(outputs.len(), transaction.outputs.len());
    for (index, root) in [first, tip(1), second].into_iter().enumerate() {
        let live = outputs[index]
            .as_ref()
            .expect("submitted output remains live");
        assert_eq!(live.coroutine, root);
        assert_eq!(live.output.as_ref(), &transaction.outputs[index]);
    }
    assert_eq!(
        ledger.accounts.read().await[&signer]
            .last_nonce
            .load(Ordering::Relaxed),
        2
    );
    assert_eq!(ledger.blocks.read().await.len(), 2);
    Ok(())
}

struct EmptyClient;

impl Client for EmptyClient {
    async fn get_contract(&self, _: [u8; 32]) -> anyhow::Result<Bytes> {
        anyhow::bail!("event fixture has no imported contracts")
    }

    async fn get_input_utxo(&self, _: &TransactionInput) -> anyhow::Result<TransactionOutput> {
        anyhow::bail!("event fixture has no input UTXOs")
    }
}

#[tokio::test]
async fn ordered_application_events_are_published_atomically() -> anyhow::Result<()> {
    let source = r#"
        abi Journal {
            event First(value: i32);
            event Second(value: i32);
        }

        script fn publish(value: i32) {
            emit First(value);
            emit Second(4);
            emit First(value);
        }
    "#;
    let wasm = runtime_fixture::compile_contract(source)?;
    let mut engine_config = wasmtime::Config::new();
    crate::server::configure_wasmtime(&mut engine_config);
    let engine = wasmtime::Engine::new(&engine_config)?;
    let wizer = Wizer::new();
    let digest: [u8; 32] = Sha256::digest(&wasm).into();
    let mut imports = HashMap::new();
    let compiled =
        compile_contract(&EmptyClient, &engine, &wizer, &wasm, &digest, &mut imports).await?;
    let export = compiled.get_coordination_script("publish")?;
    let signer = SigningKey::from_bytes(&[0x42; 32]).verifying_key();
    let ledger = Ledger::new(
        engine.clone(),
        1,
        1_000_000,
        "fixture",
        signer,
        stream::empty(),
        CardanoCtx::default(),
    )
    .await?;
    let mut store = Store::new(&engine, Ctx::default());

    let mut pending = Vec::new();
    for value in [9, 12] {
        store.set_fuel(1_000_000)?;
        let (mut transaction, _) = call_coordination_script(
            &mut store,
            &EmptyClient,
            &wizer,
            &compiled,
            &wasm,
            &export,
            &mut imports,
            vec![CoordinationScriptArg::Val(Val::S32(value))],
            &mut [],
            &mut Vec::new(),
            None,
        )
        .await?;
        let observations = transaction
            .events
            .iter()
            .map(|event| {
                (
                    event.abi_name.as_ref(),
                    event.name.as_ref(),
                    event.params.as_ref(),
                )
            })
            .collect::<Vec<_>>();
        assert_eq!(
            observations,
            [
                ("journal", "first", [value as u8].as_slice()),
                ("journal", "second", [4].as_slice()),
                ("journal", "first", [value as u8].as_slice()),
            ]
        );
        transaction.nonces.insert(signer.to_bytes(), 1);
        pending.push(transaction);
    }
    let [accepted, rejected]: [Transaction; 2] = pending.try_into().expect("two calls");
    let accepted_digest = accepted.digest()?;
    let rejected_digest = rejected.digest()?;
    println!("accepted-events digest: {}", hex::encode(accepted_digest));
    println!("rejected-events digest: {}", hex::encode(rejected_digest));

    let response = ledger
        .handle_transaction_post(Bytes::new(), vec![signer], accepted.clone())
        .await?;
    assert_eq!(response.status(), http::StatusCode::CREATED);
    let encoded = ledger.transactions.read().await[&accepted_digest]
        .encoded
        .clone();
    let (published,) = wrpc::unpack::<(Result<types::Transaction, types::GetError>,)>(
        BytesMut::from(encoded.as_ref()),
    )?;
    let published = Transaction::from(published.expect("published record can be read"));
    assert_eq!(published, accepted);

    let error = ledger
        .handle_transaction_post(Bytes::new(), vec![signer], rejected)
        .await
        .expect_err("the nonce has already been used");
    assert!(matches!(
        error,
        TransactionPostError::NonceTooLow {
            last_nonce: 1,
            nonce: 1,
            ..
        }
    ));
    let transactions = ledger.transactions.read().await;
    assert_eq!(transactions.len(), 1);
    assert_eq!(transactions[&accepted_digest].encoded, encoded);
    assert!(!transactions.contains_key(&rejected_digest));
    assert_eq!(
        ledger.accounts.read().await[&signer]
            .last_nonce
            .load(Ordering::Relaxed),
        1
    );
    assert_eq!(ledger.blocks.read().await.len(), 1);
    Ok(())
}
