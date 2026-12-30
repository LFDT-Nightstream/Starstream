use core::time::Duration;

use std::collections::BTreeMap;
use std::ffi::OsStr;
use std::process::{Output, Stdio};
use std::sync::Arc;

use anyhow::{Context as _, ensure};
use ed25519_dalek::SigningKey;
use futures::TryStreamExt as _;
use sha2::{Digest as _, Sha256};
use starstream_ledger::client::build_publish_envelope;
use starstream_ledger::server::Ledger;
use starstream_ledger::{CardanoCtx, Publish, Transaction, decode_state, encode_digest};
use tempfile::NamedTempFile;
use tokio::fs;
use tokio::process::Command;
use tokio::try_join;

#[path = "../../starstream-ledger/tests/common/mod.rs"]
pub mod ledger;
pub use ledger::*;

async fn run_cli(args: impl IntoIterator<Item = impl AsRef<OsStr>>) -> anyhow::Result<Vec<u8>> {
    let cmd = Command::new(env!("CARGO_BIN_EXE_starstream-ledger-cli"))
        .args(args)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::inherit())
        .spawn()
        .context("failed to spawn CLI process")?;
    let Output { status, stdout, .. } = cmd
        .wait_with_output()
        .await
        .context("failed to wait for CLI")?;
    ensure!(status.success());
    Ok(stdout)
}

fn assert_score_transaction(tx: &[u8], digest: &str) -> Transaction {
    let tx: Transaction = minicbor::decode(tx).expect("failed to decode transaction");
    assert_eq!(tx.inputs, []);
    let [utxo] = tx.outputs.as_slice() else {
        panic!("invalid outputs: {:?}", tx.outputs)
    };
    assert_eq!(encode_digest(&utxo.contract), digest);
    assert_eq!(utxo.instance.as_ref(), "score-progress");
    tx
}

#[tokio::test]
async fn cli() {
    let account = run_cli(["key", "generate"]).await.unwrap();
    let mut buf = [0u8; 32];
    hex::decode_to_slice(account.trim_ascii_end(), &mut buf)
        .expect("failed to parse generated key");
    let account = SigningKey::from_bytes(&buf);

    let account_file = NamedTempFile::new().unwrap();
    fs::write(&account_file, hex::encode(account.to_bytes()))
        .await
        .expect("failed to write account key file");

    let admin_file = NamedTempFile::new().unwrap();
    fs::write(&admin_file, hex::encode(ADMIN.to_bytes()))
        .await
        .expect("failed to write admin key file");

    let mut engine_config = wasmtime::Config::default();
    starstream_ledger::server::configure_wasmtime(&mut engine_config);
    let engine = wasmtime::Engine::new(&engine_config).unwrap();

    let score_wasm = NamedTempFile::new().unwrap();
    fs::write(&score_wasm, &*SCORE_WASM)
        .await
        .with_context(|| format!("failed to write Wasm to `{}`", score_wasm.path().display()))
        .unwrap();

    let score_digest = run_cli(["digest", &score_wasm.path().to_string_lossy()])
        .await
        .unwrap();
    let score_digest = str::from_utf8(&score_digest)
        .expect("contract digest is not valid UTF-8")
        .trim_end();

    let tx_file = NamedTempFile::new().unwrap();
    let envelope_file = NamedTempFile::new().unwrap();
    let stdout = run_cli([
        "contract",
        "script",
        "call",
        "--key",
        &account_file.path().to_string_lossy(),
        "--network",
        NETWORK,
        "--nonce",
        "1",
        "--output-envelope",
        &envelope_file.path().to_string_lossy(),
        "--sign-only",
        "--output-transaction",
        &tx_file.path().to_string_lossy(),
        "--import",
        &score_wasm.path().to_string_lossy(),
        score_digest,
        "example",
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"()\n");
    let tx = fs::read(&tx_file).await.unwrap();
    let tx = assert_score_transaction(&tx, score_digest);

    let stdout = run_cli(["transaction", "show", &tx_file.path().to_string_lossy()])
        .await
        .unwrap();
    let shown: toml::Value = toml::from_slice(&stdout).expect("failed to decode transaction TOML");
    assert_eq!(shown, toml::Value::try_from(&tx).unwrap());

    let require_hash_preimage_wasm = NamedTempFile::new().unwrap();
    fs::write(&require_hash_preimage_wasm, &*REQUIRE_HASH_PREIMAGE_WASM)
        .await
        .with_context(|| {
            format!(
                "failed to write Wasm to `{}`",
                require_hash_preimage_wasm.path().display()
            )
        })
        .unwrap();
    let require_hash_preimage_digest =
        encode_digest(&Sha256::digest(&*REQUIRE_HASH_PREIMAGE_WASM).into());

    let fund_file = NamedTempFile::new().unwrap();
    let stdout = run_cli([
        "account",
        "fund",
        "--key",
        &admin_file.path().to_string_lossy(),
        "--network",
        NETWORK,
        "--nonce",
        "1",
        "--output-envelope",
        &fund_file.path().to_string_lossy(),
        "--sign-only",
        &hex::encode(ADMIN.verifying_key().to_bytes()),
        &u64::MAX.to_string(),
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"");

    let publish_file = NamedTempFile::new().unwrap();
    let stdout = run_cli([
        "contract",
        "publish",
        "--key",
        &admin_file.path().to_string_lossy(),
        "--network",
        NETWORK,
        "--nonce",
        "1",
        "--output-envelope",
        &publish_file.path().to_string_lossy(),
        "--sign-only",
        &require_hash_preimage_wasm.path().to_string_lossy(),
    ])
    .await
    .unwrap();
    assert_eq!(
        stdout,
        format!("{require_hash_preimage_digest}\n").as_bytes()
    );

    let create_file = NamedTempFile::new().unwrap();
    let stdout = run_cli([
        "contract",
        "script",
        "call",
        "--key",
        &admin_file.path().to_string_lossy(),
        "--network",
        NETWORK,
        "--nonce",
        "2",
        "--output-envelope",
        &create_file.path().to_string_lossy(),
        "--sign-only",
        "--import",
        &score_wasm.path().to_string_lossy(),
        score_digest,
        "example",
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"()\n");

    let state_file = NamedTempFile::new().unwrap();
    let stdout = run_cli([
        "state",
        "pack",
        "--output",
        &state_file.path().to_string_lossy(),
        &fund_file.path().to_string_lossy(),
        &publish_file.path().to_string_lossy(),
        &create_file.path().to_string_lossy(),
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"");
    let state = fs::read(&state_file).await.unwrap();
    let blocks: Vec<_> = decode_state(&state[..]).try_collect().await.unwrap();
    let (fund, publish, create) = try_join!(
        fs::read(&fund_file),
        fs::read(&publish_file),
        fs::read(&create_file)
    )
    .unwrap();
    assert_eq!(blocks, [[fund, publish, create]]);

    let ledger = Ledger::new(
        engine.clone(),
        128,
        u64::MAX,
        false,
        NETWORK,
        ADMIN.verifying_key(),
        decode_state(&state[..]),
        CardanoCtx::default(),
    )
    .await
    .unwrap();
    let ledger = Arc::new(ledger);
    let (lis, addr) = bind_tcp_listener().await.unwrap();
    let (ledger, shutdown) = ledger.serve_http(lis, Duration::from_secs(30));
    let ledger = tokio::spawn(ledger);

    let publish_envelope = build_publish_envelope(
        account.clone(),
        NETWORK,
        Publish {
            nonce: 1,
            wasm: SCORE_WASM.clone(),
        },
    )
    .unwrap();
    let publish_cost = publish_envelope.len();

    let stdout = run_cli(["--url", &format!("http://{addr}"), "block", "height"])
        .await
        .unwrap();
    assert_eq!(stdout, b"1\n");

    let stdout = run_cli(["--url", &format!("http://{addr}"), "network", "name"])
        .await
        .unwrap();
    assert_eq!(stdout, format!("{NETWORK}\n").as_bytes());

    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "account",
        "fund",
        "--key",
        &admin_file.path().to_string_lossy(),
        &hex::encode(account.verifying_key().to_bytes()),
        &publish_cost.to_string(),
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"");

    let stdout = run_cli(["--url", &format!("http://{addr}"), "admin", "nonce"])
        .await
        .unwrap();
    assert_eq!(stdout, b"2\n");

    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "account",
        "balance",
        &hex::encode(account.verifying_key().to_bytes()),
    ])
    .await
    .unwrap();
    assert_eq!(stdout, format!("{publish_cost}\n").as_bytes());

    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "account",
        "nonce",
        &hex::encode(account.verifying_key().to_bytes()),
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"0\n");

    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "contract",
        "publish",
        "--key",
        &account_file.path().to_string_lossy(),
        &score_wasm.path().to_string_lossy(),
    ])
    .await
    .unwrap();
    assert_eq!(stdout, format!("{score_digest}\n").as_bytes());

    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "account",
        "nonce",
        &hex::encode(account.verifying_key().to_bytes()),
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"1\n");

    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "account",
        "balance",
        &hex::encode(account.verifying_key().to_bytes()),
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"0\n");

    let stdout = run_cli(["--url", &format!("http://{addr}"), "block", "height"])
        .await
        .unwrap();
    assert_eq!(stdout, b"3\n");

    let stdout = run_cli(["--url", &format!("http://{addr}"), "block", "get", "2"])
        .await
        .unwrap();
    assert_eq!(
        stdout,
        format!("{}\n", hex::encode(&publish_envelope)).as_bytes()
    );

    let tx_file = NamedTempFile::new().unwrap();
    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "contract",
        "script",
        "call",
        "--key",
        &account_file.path().to_string_lossy(),
        "--output-transaction",
        &tx_file.path().to_string_lossy(),
        &encode_digest(&Sha256::digest(&*SCORE_WASM).into()),
        "example",
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"()\n");
    let tx = fs::read(&tx_file).await.unwrap();
    let tx_digest = encode_digest(&Sha256::digest(&tx).into());
    let tx = assert_score_transaction(&tx, score_digest);
    assert_eq!(
        tx.nonces,
        BTreeMap::from([(account.verifying_key().to_bytes(), 2)])
    );

    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "account",
        "nonce",
        &hex::encode(account.verifying_key().to_bytes()),
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"2\n");

    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "utxo",
        "wit",
        &tx_digest,
        "0",
    ])
    .await
    .unwrap();
    assert_eq!(
        str::from_utf8(&stdout).unwrap(),
        r#"package starstream:ledger;

interface utxo {
  score-get-chips: func() -> u64;

  score-get-mult: func() -> u64;

  score-plus-chips: func(chips2: u64);

  score-plus-mult: func(mult2: u64);

  score-mult-mult: func(mult-pct: u64);

  score-finish: func();
}

"#
    );

    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "utxo",
        "call",
        &tx_digest,
        "0",
        "score-get-chips",
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"(42)\n");

    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "utxo",
        "call",
        &tx_digest,
        "0",
        "score-plus-chips",
        "1",
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"()\n");

    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "contract",
        "script",
        "call",
        "--key",
        &account_file.path().to_string_lossy(),
        "--network",
        NETWORK,
        "--nonce",
        "3",
        "--output-envelope",
        &envelope_file.path().to_string_lossy(),
        "--sign-only",
        &require_hash_preimage_digest,
        "--import",
        &require_hash_preimage_wasm.path().to_string_lossy(),
        "create-hash",
        "42",
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"(0)\n");

    let exported_file = NamedTempFile::new().unwrap();
    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "state",
        "export",
        "--output",
        &exported_file.path().to_string_lossy(),
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"");
    let exported = fs::read(&exported_file).await.unwrap();
    let exported_blocks: Vec<_> = decode_state(&exported[..]).try_collect().await.unwrap();
    assert_eq!(exported_blocks.len(), 4);
    assert_eq!(exported_blocks[..1], blocks[..]);
    assert_eq!(exported_blocks[2], [publish_envelope]);

    shutdown.notify_one();
    ledger.await.expect("ledger task panicked");

    let ledger = Ledger::new(
        engine,
        128,
        u64::MAX,
        false,
        NETWORK,
        ADMIN.verifying_key(),
        decode_state(&exported[..]),
        CardanoCtx::default(),
    )
    .await
    .unwrap();
    let ledger = Arc::new(ledger);
    let (lis, addr) = bind_tcp_listener().await.unwrap();
    let (ledger, shutdown) = ledger.serve_http(lis, Duration::from_secs(30));
    let ledger = tokio::spawn(ledger);

    let reexported_file = NamedTempFile::new().unwrap();
    let stdout = run_cli([
        "--url",
        &format!("http://{addr}"),
        "state",
        "export",
        "--output",
        &reexported_file.path().to_string_lossy(),
    ])
    .await
    .unwrap();
    assert_eq!(stdout, b"");
    let reexported = fs::read(&reexported_file).await.unwrap();
    assert_eq!(reexported, exported);

    shutdown.notify_one();
    ledger.await.expect("ledger task panicked");
}
