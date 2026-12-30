use super::*;
use minicbor::bytes::ByteVec;
use starstream_ledger::wrpc::unpack_val;
use std::{env, fs, path::Path, process};
use wasmtime::component::{Type, Val};

const COIN: &str = r#"
    abi Balance {
        fn debit();
    }
    utxo Coin {
        storage {
            let mut amount: u64;
        }
        main fn new(pub value: u64) {
            amount = value;
            yield(Balance);
        }
        impl Balance {
            fn debit() {
                amount = amount - 10;
            }
        }
    }
    script fn create() {
        let start = Coin::new(100);
    }
    script fn spend(coin: Coin) {
        coin.debit();
        let payment = Coin::new(10);
    }
"#;

#[tokio::test]
#[ignore = "Nebula proofs, run with --release -- --ignored --nocapture"]
async fn three_spends_of_change() -> anyhow::Result<()> {
    const SAVED: &str = "coin.cbor";
    let engine = &*common::ENGINE;
    let wizer = Wizer::new();
    let mut prover = TransactionProver::new(ProofEngine::Optimized);
    let tmp = Path::new(env!("CARGO_TARGET_TMPDIR")).canonicalize()?;
    if env::current_dir()?.parent() == Some(tmp.as_path()) {
        let (wasm, chain): (ByteVec, [Transaction; 4]) = minicbor::decode(&fs::read(SAVED)?)?;
        for [parent, spend] in chain.array_windows() {
            let ledger = ProofFixture {
                wasm: &wasm,
                previous: Some(parent),
            };
            verify_transaction_proof(&mut prover, spend, &ledger, engine, &wizer).await?;
        }

        let [issued, mut first, mut second, _] = chain;
        first.outputs[0].state = issued.outputs[0].state.clone();
        second.inputs[0].transaction = first.digest()?;
        let stale = ProofFixture {
            wasm: &wasm,
            previous: Some(&first),
        };
        assert!(
            verify_transaction_proof(&mut prover, &second, &stale, engine, &wizer)
                .await
                .is_err(),
            "accepted the issuance snapshot in place of the first change"
        );
        fs::remove_file(SAVED)?;
        return Ok(());
    }

    let wasm = common::compile_contract(COIN)?;
    let digest = Sha256::digest(&wasm).into();
    let mut imports = HashMap::new();
    let contract = compile_contract(
        &TestClient(None),
        engine,
        &wizer,
        &wasm,
        &digest,
        &mut imports,
    )
    .await?;
    let coin = contract.get_utxo("coin")?;
    let storage = coin.storage().expect("Coin has storage");
    let check_coin = |output: &TransactionOutput, expected: i64| -> anyhow::Result<()> {
        assert_eq!(output.contract, digest);
        assert_eq!(output.instance.as_ref(), "coin");
        assert_eq!(output.methods, [common::method_hash("debit")].into());
        let Val::Record(fields) = unpack_val(Type::Record(storage.ty().clone()), &output.storage)?
        else {
            anyhow::bail!("expected Coin storage record")
        };
        let amount = fields.into_iter().find(|(name, _)| name == "amount");
        assert_eq!(amount.map(|(_, value)| value), Some(Val::S64(expected)));
        Ok(())
    };
    let key = common::ADMIN.verifying_key().to_bytes();
    let (issued, call) = call_coordination_script(
        &mut Store::new(engine, Ctx::default()),
        &TestClient(None),
        &wizer,
        &contract,
        &wasm,
        &contract.get_coordination_script("create")?,
        &mut imports,
        vec![],
        BTreeMap::from([(key, 1)]),
        &mut [],
        &mut vec![],
        None,
    )
    .await?;
    call?;
    assert!(issued.inputs.is_empty());
    assert!(issued.proof.is_empty());
    assert_eq!(issued.outputs.len(), 1);
    check_coin(&issued.outputs[0], 100)?;

    let spend = contract.get_coordination_script("spend")?;
    let mut chain = vec![issued];
    for (nonce, remaining) in [(2, 90), (3, 80), (4, 70)] {
        let parent = chain.last().unwrap();
        let ledger = ProofFixture {
            wasm: &wasm,
            previous: Some(parent),
        };
        let input = TransactionInput::new(parent.digest()?, 0);
        let mut store = Store::new(engine, Ctx::default());
        let (transaction, call) = call_coordination_script(
            &mut store,
            &ledger,
            &wizer,
            &contract,
            &wasm,
            &spend,
            &mut imports,
            vec![input.clone().into()],
            BTreeMap::from([(key, nonce)]),
            &mut [],
            &mut vec![],
            Some(&mut prover),
        )
        .await?;
        let call = call?;
        assert_eq!(call.execution.traces.len(), 3);
        let transaction = ledger
            .round_trip(&mut prover, store, call, transaction)
            .await?;
        assert_eq!(transaction.inputs, [input]);
        let [change, payment] = transaction.outputs.as_slice() else {
            anyhow::bail!("expected change and payment")
        };
        assert_eq!(change.input, Some(0));
        assert_eq!(change.coroutine, parent.outputs[0].coroutine);
        assert_eq!(payment.input, None);
        assert_ne!(payment.coroutine, change.coroutine);
        check_coin(change, remaining)?;
        check_coin(payment, 10)?;
        chain.push(transaction);
    }

    drop(prover);
    let directory = tmp.join(format!("coin-{}", process::id()));
    fs::create_dir(&directory)?;
    fs::write(
        directory.join(SAVED),
        minicbor::to_vec((ByteVec::from(wasm), chain))?,
    )?;
    let status = process::Command::new(env::current_exe()?)
        .current_dir(&directory)
        .args(["--ignored", "--exact", "coin::three_spends_of_change"])
        .status()?;
    ensure!(status.success(), "fresh ledger verification failed");
    fs::remove_dir(directory)?;
    Ok(())
}
