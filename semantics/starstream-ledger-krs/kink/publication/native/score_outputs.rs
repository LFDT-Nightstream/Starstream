use super::{LocalLedger, NETWORK, original_score_fund, output_snapshot, score_publish_attempt};
use anyhow::{Result, ensure};
use bytes::BytesMut;
use ed25519_dalek::SigningKey;
use http::{Request, StatusCode, Uri};
use http_body_util::{BodyExt as _, Full};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_ledger::client::http::{ClientBuilder, build_transaction_request};
use starstream_ledger::client::runtime::{Ctx, compile_contract};
use starstream_ledger::server::Ledger;
use starstream_ledger::{
    CardanoCtx, Transaction, TransactionInput, TransactionOutput, encode_digest,
};
use starstream_runtime::{Contract, ContractLookup};
use tokio_util::codec::Encoder as _;
use wasmtime::component::{Component, Type, Val};
use wasmtime::{Engine, Store};
use wasmtime_wizer::{WasmtimeWizerComponent, Wizer};
use wrpc::wasmtime::ValEncoder;

struct NoContractLookup;
impl ContractLookup<Ctx> for NoContractLookup {
    fn get_contract(&self, external_id: &str) -> wasmtime::Result<Contract<Ctx>> {
        wasmtime::bail!("unexpected contract import {external_id}")
    }
}

async fn genesis(wasm: &[u8], digest: [u8; 32]) -> Result<TransactionOutput> {
    let mut config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut config);
    let engine = Engine::new(&config).map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let wizer = Wizer::new();
    let (instrumentation, bytes) = wizer.instrument_component(wasm)?;
    let component =
        Component::from_binary(&engine, &bytes).map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let contract = Contract::new(&component, None, NoContractLookup)
        .map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let run = contract
        .get_coordination_script("example")
        .map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let resource = contract
        .get_utxo("score-progress")
        .map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let storage = resource
        .storage()
        .ok_or_else(|| anyhow::anyhow!("missing Score storage export"))?;
    let mut store = Store::new(&engine, Ctx::default());
    let instance = contract
        .instantiate(&mut store)
        .await
        .map_err(|error| anyhow::anyhow!("{error:#}"))?;
    instance
        .call_coordination_script(&mut store, &run, &[], &mut [])
        .await
        .map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let [output] = store.data().outputs.as_slice() else {
        anyhow::bail!("expected exactly one original Score output");
    };
    let output = output.clone();
    let saved_instance = output.instance();
    let fields = output
        .storage(storage)
        .call_get(&mut store)
        .await
        .map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let mut encoded = BytesMut::new();
    ValEncoder::new(Type::Record(storage.ty().clone()))
        .encode(&Val::Record(fields), &mut encoded)?;
    let snapshot = wizer
        .snapshot_component(
            &instrumentation,
            &mut WasmtimeWizerComponent {
                store: &mut store,
                instance: saved_instance,
            },
        )
        .await?;
    let expected = [
        "get_chips",
        "get_mult",
        "plus_chips",
        "plus_mult",
        "mult_mult",
        "finish",
    ]
    .map(|name| {
        let hash = Sha256::digest(name.as_bytes());
        let word = |index: usize| u64::from_le_bytes(hash[index..index + 8].try_into().unwrap());
        (word(0), word(8), word(16), word(24))
    })
    .into_iter()
    .collect();
    Ok(TransactionOutput {
        contract: digest,
        instance: "score-progress".into(),
        methods: expected,
        storage: encoded.to_vec().into(),
        state: starstream_ledger::runtime::parse_state(&snapshot).collect::<Result<_>>()?,
        input: None,
    })
}

pub async fn observe(wasm: &[u8]) -> Result<Value> {
    let digest: [u8; 32] = Sha256::digest(wasm).into();
    ensure!(
        hex::encode(digest) == "2d20c7de85815c0a6ead182df326a94b8c0293caccbd5a5f564802d9095cfd6e"
    );
    let genesis = genesis(wasm, digest).await?;
    let mut config = wasmtime::Config::default();
    starstream_ledger::server::configure_wasmtime(&mut config);
    let engine = Engine::new(&config).map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let admin = SigningKey::from_bytes(&[0x42; 32]);
    let key = admin.verifying_key();
    let ledger = Ledger::new(
        engine,
        128,
        u64::MAX,
        NETWORK,
        key,
        [genesis.clone(), genesis.clone()],
        CardanoCtx::default(),
    );
    let base = Uri::from_static("/");
    let client =
        ClientBuilder::new(LocalLedger(&ledger), LocalLedger(&ledger), base.clone()).build();
    ensure!(client.get_genesis().await? == [genesis.clone(), genesis.clone()]);
    ensure!(
        original_score_fund(&ledger, &base, admin.clone(), 1, 9021)
            .await?
            .0
            == StatusCode::OK
    );
    ensure!(score_publish_attempt(&ledger, &base, admin.clone(), wasm, 1).await?["status"] == 402);
    ensure!(score_publish_attempt(&ledger, &base, admin.clone(), wasm, 1).await?["status"] == 409);
    ensure!(
        original_score_fund(&ledger, &base, admin.clone(), 2, 1000)
            .await?
            .0
            == StatusCode::OK
    );
    ensure!(score_publish_attempt(&ledger, &base, admin.clone(), wasm, 2).await?["status"] == 201);

    let mut imports = Default::default();
    let compiled = compile_contract(
        &client,
        client.engine(),
        client.wizer(),
        wasm,
        None,
        &mut imports,
    )
    .await?;
    let example = compiled
        .get_coordination_script("example")
        .map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let creation = client
        .call_coordination_script(
            &mut Store::new(client.engine(), Ctx::default()),
            &compiled,
            wasm,
            &example,
            &mut imports,
            vec![],
            &mut [],
            &mut vec![],
            None,
        )
        .await?;
    ensure!(creation.inputs.is_empty() && creation.events.is_empty() && creation.proof.is_empty());
    let [created] = creation.outputs.as_slice() else {
        anyhow::bail!("expected one derived original output");
    };
    ensure!(created.contract == genesis.contract && created.instance == genesis.instance);
    ensure!(created.storage == genesis.storage && created.methods == genesis.methods);
    let nonce = |number| [(key.to_bytes(), number)].into();
    let submit = |transaction| client.transact(admin.clone(), NETWORK, transaction);
    let reject = |transaction: Transaction| {
        let run = submit(transaction.clone());
        async move {
            let digest = hex::encode(transaction.digest()?);
            let message = run
                .await
                .expect_err("expected failed submission")
                .to_string();
            Ok::<_, anyhow::Error>((digest, message))
        }
    };
    let (missing_digest, missing) = reject(creation.clone()).await?;
    ensure!(client.block_height().await? == 3);
    let first_genesis = TransactionInput::genesis(0);
    let second_genesis = TransactionInput::genesis(1);
    let (duplicate_digest, duplicate) = reject(Transaction {
        inputs: vec![first_genesis.clone(), first_genesis.clone()],
        nonces: nonce(3),
        ..creation.clone()
    })
    .await?;
    ensure!(client.block_height().await? == 3);
    let transaction = Transaction {
        inputs: vec![first_genesis.clone()],
        nonces: nonce(3),
        ..creation.clone()
    };
    let first = submit(transaction.clone()).await?;
    ensure!(
        first == transaction.digest()?
            && client.get_transaction(first).await?.as_ref() == Some(&transaction)
    );
    let height = client.block_height().await?;
    ensure!(height == 4);
    let first_output = TransactionInput::new(first, 0);
    let first_tip = client.get_coroutine_tip(&first_genesis).await?;
    let new_tip = client.get_coroutine_tip(&first_output).await?;
    ensure!(first_tip.is_none() && new_tip == Some(first_output.clone()));
    let original_envelope = client
        .get_transaction_envelope(&first)
        .await?
        .ok_or_else(|| anyhow::anyhow!("missing accepted transaction envelope"))?;
    let original_block = client.get_block(height).await?;
    ensure!(original_block == Some(vec![original_envelope.clone()]));
    let original_nonce = client.get_account_nonce(&key).await?;
    ensure!(original_nonce == Some(3));
    let second_genesis_tip = client.get_coroutine_tip(&second_genesis).await?;
    ensure!(second_genesis_tip.as_ref() == Some(&second_genesis));

    let request = build_transaction_request(&base, admin.clone(), NETWORK, transaction.clone())?;
    let (parts, body) = request.into_parts();
    let replayed_envelope = body.collect().await?.to_bytes();
    ensure!(
        replayed_envelope == original_envelope,
        "the replay must reuse the accepted signed bytes"
    );
    let response = ledger
        .handle_http(Request::from_parts(parts, Full::new(replayed_envelope)))
        .await?;
    let replay_status = response.status();
    let replay_message = response.into_body().collect().await?.to_bytes();
    let replay_message = std::str::from_utf8(&replay_message)?;
    ensure!(replay_status == StatusCode::CONFLICT);
    ensure!(replay_message == format!("transaction `{}` already exists", encode_digest(&first)));

    let replay_height = client.block_height().await?;
    let replay_nonce = client.get_account_nonce(&key).await?;
    let record_unchanged = client.get_transaction(first).await?.as_ref() == Some(&transaction)
        && client.get_transaction_envelope(&first).await?.as_ref() == Some(&original_envelope);
    let block_unchanged = client.get_block(height).await? == original_block;
    let tips_unchanged = client.get_coroutine_tip(&first_genesis).await? == first_tip
        && client.get_coroutine_tip(&first_output).await? == new_tip
        && client.get_coroutine_tip(&second_genesis).await? == second_genesis_tip;
    ensure!(replay_height == height && replay_nonce == original_nonce);
    ensure!(record_unchanged && block_unchanged && tips_unchanged);
    let (stale_digest, stale) = reject(Transaction {
        outputs: vec![],
        ..transaction.clone()
    })
    .await?;
    ensure!(client.block_height().await? == 4);
    let (spent_digest, spent) = reject(Transaction {
        nonces: nonce(4),
        outputs: vec![],
        ..transaction.clone()
    })
    .await?;
    ensure!(client.block_height().await? == 4);

    let get_genesis = client
        .call_utxo_method(&second_genesis, "get-chips", &[])
        .await?;
    let get_published = client
        .call_utxo_method(&first_output, "get-chips", &[])
        .await?;
    ensure!(get_genesis == &[42][..] && get_published == &[42][..]);
    let mut continuation = Transaction {
        inputs: vec![second_genesis.clone()],
        outputs: creation.outputs.clone(),
        events: vec![],
        proof: Box::default(),
        nonces: nonce(4),
        required_signers: Default::default(),
    };
    continuation.outputs[0].input = Some(1);
    let (out_of_range_digest, out_of_range) = reject(continuation.clone()).await?;
    ensure!(client.block_height().await? == 4);
    continuation.outputs[0].input = Some(0);
    let mut swapped = continuation.clone();
    swapped.outputs[0].instance = "other".into();
    let (different_digest, different) = reject(swapped).await?;
    ensure!(client.block_height().await? == 4);
    let second = submit(continuation.clone()).await?;
    let second_tip = client.get_coroutine_tip(&second_genesis).await?;
    ensure!(
        second == continuation.digest()?
            && client.get_transaction(second).await?.as_ref() == Some(&continuation)
    );
    ensure!(second_tip == Some(TransactionInput::new(second, 0)));
    Ok(json!({
        "genesis": [output_snapshot(&genesis), output_snapshot(&genesis)], "created": output_snapshot(created),
        "account": hex::encode(key.to_bytes()), "published": hex::encode(first), "continued": hex::encode(second),
        "required_signers": transaction.required_signers,
        "getters": [hex::encode(get_genesis), hex::encode(get_published)],
        "first_genesis_tip_absent": first_tip.is_none(), "new_output_is_tip": new_tip == Some(first_output),
        "continued_genesis_tip_moved": second_tip == Some(TransactionInput::new(second, 0)),
        "new_height": height, "final_height": client.block_height().await?,
        "duplicate_submission": {
            "digest": hex::encode(first), "status": replay_status.as_u16(), "message": replay_message,
            "height": replay_height, "account_nonce": replay_nonce, "record_unchanged": record_unchanged,
            "block_unchanged": block_unchanged, "tips_unchanged": tips_unchanged,
        },
        "rejected_digests": { "missing_nonce": missing_digest, "duplicate_input": duplicate_digest,
            "reused_nonce": stale_digest, "spent_input": spent_digest, "missing_continuation": out_of_range_digest, "changed_instance": different_digest },
        "rejections": { "missing_nonce": missing, "duplicate_input": duplicate, "reused_nonce": stale,
            "spent_input": spent, "missing_continuation": out_of_range, "changed_instance": different },
    }))
}
