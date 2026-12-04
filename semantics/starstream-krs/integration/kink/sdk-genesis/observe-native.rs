//! Decoded SDK genesis controls from the frozen Starstream source.

use std::collections::HashMap;
use std::env;
use std::fs;
use std::path::Path;

use anyhow::{Context as _, ensure};
use bytes::Bytes;
use ed25519_dalek::SigningKey;
use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};

use super::Ledger;
use crate::genesis::Genesis;
use crate::server::{DEFAULT_FUEL, DEFAULT_MAX_REQUESTS};
use crate::{CardanoCtx, encode_digest};

const COMPONENT_DIGEST: &str = "a6225631058a6d1bb1a412f20488120a41815df3622edc9bc9de2b217170918f";
const CANONICAL_DIGEST: &str = "bciqkmiswgecyu3i3wgsbf4qerajauqmblxzwelw4tpe54kzbofyjddy";
const ADMIN_PUBLIC_KEY: &str = "de7f5ec1c84e76a930b476df44f310c585274a17af4371a23fc9cf3ce9b618f7";

async fn start(contract: &str, imports: &HashMap<[u8; 32], Bytes>) -> anyhow::Result<Ledger> {
    let genesis: Genesis =
        serde_json::from_value(json!({"scripts": [{"contract": contract, "script": "example"}]}))?;
    let admin = SigningKey::from_bytes(&Sha256::digest(b"admin").into()).verifying_key();
    ensure!(hex::encode(admin.as_bytes()) == ADMIN_PUBLIC_KEY);
    Ledger::with_genesis(
        wasmtime::Config::default(),
        u32::from(DEFAULT_MAX_REQUESTS),
        DEFAULT_FUEL,
        "dev",
        admin,
        genesis,
        imports,
        CardanoCtx::default(),
    )
    .await
}

#[tokio::test]
async fn observe_decoded_sdk_genesis() -> anyhow::Result<()> {
    let directory = env::var_os("STARSTREAM_SDK_GENESIS_CAPTURE")
        .context("set STARSTREAM_SDK_GENESIS_CAPTURE to the verified compiler output directory")?;
    let directory = Path::new(&directory);
    let component = fs::read(directory.join("score.component.wasm"))?;
    let raw = fs::read(directory.join("contract.sha256"))?;
    let digest: [u8; 32] = Sha256::digest(&component).into();
    ensure!(component.len() == 9992 && raw == digest && hex::encode(digest) == COMPONENT_DIGEST);
    let contract = encode_digest(&digest);
    ensure!(contract == CANONICAL_DIGEST);

    let imports = HashMap::from([(digest, Bytes::from(component))]);
    let ledger = start(&contract, &imports)
        .await
        .context("SDK genesis with import")?;
    let genesis_outputs = ledger.genesis.outputs.read().await;
    let outputs: Vec<Value> = genesis_outputs
        .iter()
        .map(|output| serde_json::to_value(output.as_ref().map(|entry| entry.output.as_ref())))
        .collect::<serde_json::Result<_>>()?;
    let index_zero = genesis_outputs
        .first()
        .and_then(Option::as_ref)
        .map(|entry| entry.output.clone());
    let index_one = genesis_outputs
        .get(1)
        .and_then(Option::as_ref)
        .map(|entry| entry.output.clone());
    drop(genesis_outputs);
    let block_count = ledger.blocks.read().await.len();
    let missing_message = start(&contract, &HashMap::new())
        .await
        .err()
        .map(|error| format!("{error:#}"));
    println!(
        "SDK_GENESIS_OBSERVATION={}",
        json!({
            "contract": {"raw": hex::encode(digest), "canonical": contract},
            "startup": {"network": &*ledger.network, "block_count": block_count,
                        "outputs": outputs, "index_zero": index_zero.as_deref(),
                        "index_one": index_one.as_deref()},
            "missing_import": {"error": missing_message},
        })
    );
    let output_zero = index_zero
        .as_deref()
        .context("missing genesis output at index zero")?;
    ensure!(&*ledger.network == "dev" && block_count == 0);
    ensure!(
        outputs == vec![serde_json::to_value(output_zero)?]
            && output_zero.contract == digest
            && &*output_zero.instance == "score-progress"
            && output_zero.methods.len() == 6
            && !output_zero.state.is_empty()
            && index_one.is_none(),
        "the decoded genesis result changed"
    );

    let message = missing_message.context("genesis startup accepted a missing import")?;
    ensure!(
        message.contains(&format!("contract `{contract}` not imported")),
        "{message}"
    );
    Ok(())
}
