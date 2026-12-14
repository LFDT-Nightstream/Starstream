use super::{LocalLedger, NETWORK, output_snapshot};
use anyhow::{Result, ensure};
use ed25519_dalek::SigningKey;
use futures::stream;
use http::Uri;
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_ledger::client::build_publish_envelope;
use starstream_ledger::client::http::ClientBuilder;
use starstream_ledger::client::runtime::{Ctx, compile_contract};
use starstream_ledger::server::Ledger;
use starstream_ledger::{CardanoCtx, Publish, TransactionInput};
use wasmtime::{Engine, Store};

/// Run the original Spinner calls through the published live output's wRPC route.
pub async fn observe(wasm: &[u8]) -> Result<Value> {
    let mut config = wasmtime::Config::default();
    starstream_ledger::server::configure_wasmtime(&mut config);
    let engine = Engine::new(&config).map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let admin = SigningKey::from_bytes(&[0x42; 32]);
    let key = admin.verifying_key();
    let budget = 1_000_000;
    let initial_balance = 1 << 20;
    let ledger = Ledger::new(
        engine,
        128,
        budget,
        NETWORK,
        key,
        stream::empty(),
        CardanoCtx::default(),
    )
    .await?;
    let mut config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut config);
    let engine = Engine::new(&config).map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let client = ClientBuilder::new(LocalLedger(&ledger), Uri::from_static("/"), engine).build();
    let expected_contract: [u8; 32] = Sha256::digest(wasm).into();
    let mut imports = Default::default();
    let compiled = compile_contract(
        &client,
        client.engine(),
        client.wizer(),
        wasm,
        &expected_contract,
        &mut imports,
    )
    .await?;
    let create = compiled
        .get_coordination_script("create")
        .map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let mut transaction = client
        .call_coordination_script(
            &mut Store::new(client.engine(), Ctx::default()),
            &compiled,
            wasm,
            &create,
            &mut imports,
            vec![],
            &mut [],
            &mut vec![],
            None,
        )
        .await?;
    ensure!(
        transaction.inputs.is_empty()
            && transaction.events.is_empty()
            && transaction.proof.is_empty()
    );

    client
        .fund(admin.clone(), NETWORK, 1, &key, initial_balance)
        .await?;
    let publication = build_publish_envelope(
        admin.clone(),
        NETWORK,
        Publish {
            nonce: 2,
            wasm: wasm.into(),
        },
    )?;
    let contract = client
        .publish_contract(admin.clone(), NETWORK, 2, wasm)
        .await?;
    ensure!(contract == expected_contract);
    ensure!(client.get_contract(contract).await?.as_deref() == Some(wasm));
    transaction.nonces.insert(key.to_bytes(), 3);
    let digest = client.transact(admin, NETWORK, transaction.clone()).await?;
    ensure!(digest == transaction.digest()?);
    ensure!(client.get_transaction(digest).await?.as_ref() == Some(&transaction));
    let [output] = transaction.outputs.as_slice() else {
        anyhow::bail!("expected one Spinner output");
    };
    ensure!(output.contract == contract && output.instance.as_ref() == "spinner");
    let reference = TransactionInput::new(digest, 0);
    let spin = client
        .call_utxo_method(&reference, "spin", &[])
        .await
        .expect_err("spin must exhaust fuel");
    let fail = client
        .call_utxo_method(&reference, "fail", &[])
        .await
        .expect_err("error must trap");
    let get = client.call_utxo_method(&reference, "get", &[]).await?;
    ensure!(
        spin.root_cause().to_string()
            == "HTTP request failed with status `422 Unprocessable Entity`: execution trapped: wasm trap: all fuel consumed by WebAssembly",
        "unexpected spin response: {spin:#}"
    );
    ensure!(
        fail.root_cause().to_string()
            == "HTTP request failed with status `422 Unprocessable Entity`: execution trapped: wasm trap: wasm `unreachable` instruction executed",
        "unexpected fail response: {fail:#}"
    );
    ensure!(get == &[0][..]);
    ensure!(client.get_transaction(digest).await?.as_ref() == Some(&transaction));
    Ok(json!({
        "contract": hex::encode(contract), "digest": hex::encode(digest), "account": hex::encode(key.to_bytes()),
        "balance": initial_balance, "fee": publication.len(), "budget": budget,
        "output": output_snapshot(output), "required_signers": transaction.required_signers,
        "spin": spin.root_cause().to_string(), "fail": fail.root_cause().to_string(), "get": hex::encode(get),
    }))
}
