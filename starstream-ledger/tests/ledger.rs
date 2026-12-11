use core::net::SocketAddr;
use core::str::FromStr as _;
use core::time::Duration;

use std::collections::{BTreeMap, HashMap};
use std::sync::Arc;

use anyhow::{Context as _, bail};
use bytes::{Bytes, BytesMut};
use coset::{CoseSign1Builder, HeaderBuilder, TaggedCborSerializable as _, iana};
use ed25519_dalek::Signer as _;
use futures::stream;
use http::header::{
    ACCESS_CONTROL_ALLOW_HEADERS, ACCESS_CONTROL_ALLOW_METHODS, ACCESS_CONTROL_ALLOW_ORIGIN,
    ACCESS_CONTROL_MAX_AGE, ACCESS_CONTROL_REQUEST_HEADERS, ACCESS_CONTROL_REQUEST_METHOD, ALLOW,
    CONTENT_LENGTH, CONTENT_TYPE, ORIGIN, VARY, X_CONTENT_TYPE_OPTIONS,
};
use http::{Method, StatusCode, Uri};
use http_body_util::{BodyExt as _, Full};
use hyper_util::client::legacy::connect::HttpConnector;
use hyper_util::rt::TokioExecutor;
use sha2::{Digest as _, Sha256};
use starstream_ledger::client::http::{
    ClientBuilder, build_contract_get_request, build_contract_publish_request, build_fund_request,
    build_transaction_get_request,
};
use starstream_ledger::client::runtime::{Client, call_coordination_script, compile_contract};
use starstream_ledger::client::{
    CoordinationScriptArg, build_fund_envelope, build_publish_envelope,
};
use starstream_ledger::server::Ledger;
use starstream_ledger::wrpc::LEDGER_BLOCK_INSTANCE;
use starstream_ledger::{
    APPLICATION_COSE, APPLICATION_WRPC, CardanoCtx, CoroutineId, Envelope, Fund, Message, TokenId,
    TokenOrigin, Transaction, TransactionInput, TransactionOutput, TransactionToken,
    coroutine_seed, encode_digest,
};
use tokio::io::{AsyncReadExt as _, AsyncWriteExt as _};
use tokio_util::codec::Encoder as _;
use wasmtime::Store;
use wasmtime::component::{Component, Type, Val};
use wrpc::wasmtime::ValEncoder;
use wrpc::{FrameEncoder, FrameRef, HeaderEncoder, HeaderRef};

pub mod common;
use common::*;

pub async fn http_request(
    client: &hyper_util::client::legacy::Client<HttpConnector, Full<Bytes>>,
    req: http::Request<Full<Bytes>>,
) -> anyhow::Result<(http::response::Parts, Bytes)> {
    let res = client
        .request(req)
        .await
        .context("failed to send request")?;
    let (parts, body) = res.into_parts();
    let body = body
        .collect()
        .await
        .context("failed to receive response body")?;
    Ok((parts, body.to_bytes()))
}

fn admin_protected_header() -> coset::Header {
    HeaderBuilder::new()
        .algorithm(iana::Algorithm::EdDSA)
        .key_id(ADMIN.verifying_key().to_bytes().into())
        .build()
}

fn build_sign1_envelope(protected: coset::Header, payload: Vec<u8>) -> Vec<u8> {
    CoseSign1Builder::new()
        .protected(protected)
        .payload(payload)
        .create_signature(b"", |data| ADMIN.sign(data).to_bytes().into())
        .build()
        .to_tagged_vec()
        .unwrap()
}

async fn post_envelope(
    client: &hyper_util::client::legacy::Client<HttpConnector, Full<Bytes>>,
    addr: SocketAddr,
    envelope: Vec<u8>,
) -> (StatusCode, String) {
    let req = http::Request::builder()
        .method(Method::POST)
        .uri(format!("http://{addr}/rpc"))
        .header(CONTENT_TYPE, "application/cose")
        .body(Full::new(Bytes::from(envelope)))
        .unwrap();
    let (parts, body) = http_request(client, req).await.unwrap();
    (parts.status, String::from_utf8_lossy(&body).into_owned())
}

fn admin_nonce(nonce: u64) -> BTreeMap<[u8; 32], u64> {
    BTreeMap::from([(ADMIN.verifying_key().to_bytes(), nonce)])
}

#[tokio::test]
async fn http() {
    let mut engine_config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut engine_config);
    let engine = wasmtime::Engine::new(&engine_config).unwrap();

    let score = Component::from_binary(&engine, &SCORE_WASM)
        .map_err(anyhow::Error::from)
        .unwrap();
    let score = starstream_runtime::Contract::new(
        &score,
        &encode_digest(&SCORE_WASM_DIGEST),
        NoopContractLookup,
    )
    .unwrap();

    let score_example_export = score.get_coordination_script("example").unwrap();
    let scope_progress_utxo_export = score.get_utxo("score-progress").unwrap();
    let score_progress_utxo_storage_export = scope_progress_utxo_export.storage().unwrap();
    let mut store = Store::new(&engine, Ctx::default());
    let score = score.instantiate(&mut store).await.unwrap();
    score
        .call_coordination_script(&mut store, &score_example_export, &[], &mut [])
        .await
        .unwrap();
    let Ctx { outputs, .. } = store.data_mut();
    let [score_progress_utxo] = outputs.as_slice() else {
        panic!("invalid outputs: {outputs:?}")
    };
    let score_progress_utxo_storage = score_progress_utxo
        .storage(score_progress_utxo_storage_export)
        .call_get(&mut store)
        .await
        .unwrap();
    let mut score_progress_utxo_storage_buf = BytesMut::default();
    ValEncoder::new(Type::Record(
        score_progress_utxo_storage_export.ty().clone(),
    ))
    .encode(
        &Val::Record(score_progress_utxo_storage),
        &mut score_progress_utxo_storage_buf,
    )
    .unwrap();

    let mut engine_config = wasmtime::Config::default();
    starstream_ledger::server::configure_wasmtime(&mut engine_config);
    let engine = wasmtime::Engine::new(&engine_config).unwrap();
    let ledger = Ledger::new(
        engine,
        128,
        u64::MAX,
        false,
        NETWORK,
        ADMIN.verifying_key(),
        stream::empty(),
        CardanoCtx::default(),
    )
    .await
    .unwrap();
    let ledger = Arc::new(ledger);
    let (lis, addr) = bind_tcp_listener().await.unwrap();
    let (ledger, shutdown) = ledger.serve_http(lis, Duration::from_secs(30));
    let ledger = tokio::spawn(ledger);

    let http = hyper_util::client::legacy::Client::builder(TokioExecutor::new());
    let api_base = Uri::from_str(&format!("http://{addr}")).unwrap();
    let client =
        ClientBuilder::from_hyper(http.clone(), HttpConnector::new(), api_base.clone()).build();
    let http = http.build_http();

    let req = http::Request::builder()
        .method(Method::OPTIONS)
        .uri(format!("http://{addr}/rpc"))
        .header(ORIGIN, "http://example.com")
        .header(ACCESS_CONTROL_REQUEST_METHOD, "POST")
        .header(ACCESS_CONTROL_REQUEST_HEADERS, "content-type")
        .body(Full::default())
        .unwrap();
    let (parts, ..) = http_request(&http, req).await.unwrap();
    assert_eq!(parts.status, StatusCode::OK);
    assert_eq!(parts.headers[ACCESS_CONTROL_ALLOW_ORIGIN], "*");
    assert_eq!(parts.headers[ALLOW], "GET, HEAD, OPTIONS, POST");
    assert_eq!(
        parts.headers[ACCESS_CONTROL_ALLOW_METHODS],
        "GET, HEAD, OPTIONS, POST"
    );
    assert_eq!(parts.headers[ACCESS_CONTROL_ALLOW_HEADERS], "*");
    assert_eq!(parts.headers[ACCESS_CONTROL_MAX_AGE], "86400");

    let mut body = BytesMut::default();
    HeaderEncoder
        .encode(
            HeaderRef {
                instance: LEDGER_BLOCK_INSTANCE,
                name: "get-block",
            },
            &mut body,
        )
        .unwrap();
    FrameEncoder
        .encode(
            FrameRef {
                path: &[],
                data: &[0xff; 11],
            },
            &mut body,
        )
        .unwrap();
    let req = http::Request::builder()
        .method(Method::POST)
        .uri(format!("http://{addr}/rpc?index=0"))
        .header(CONTENT_TYPE, APPLICATION_WRPC.to_string())
        .body(Full::new(body.clone().freeze()))
        .unwrap();
    let (parts, err) = http_request(&http, req).await.unwrap();
    let err = String::from_utf8_lossy(&err);
    assert_eq!(parts.status, StatusCode::BAD_REQUEST, "{err}");
    assert_eq!(
        err,
        "query parameters are only supported for `starstream:ledger/utxo` functions"
    );

    let mut unknown = BytesMut::default();
    HeaderEncoder
        .encode(
            HeaderRef {
                instance: LEDGER_BLOCK_INSTANCE,
                name: "get-unknown",
            },
            &mut unknown,
        )
        .unwrap();
    let req = http::Request::builder()
        .method(Method::POST)
        .uri(format!("http://{addr}/rpc?index=0"))
        .header(CONTENT_TYPE, APPLICATION_WRPC.to_string())
        .body(Full::new(unknown.freeze()))
        .unwrap();
    let (parts, err) = http_request(&http, req).await.unwrap();
    let err = String::from_utf8_lossy(&err);
    assert_eq!(parts.status, StatusCode::NOT_FOUND, "{err}");

    let req = http::Request::builder()
        .method(Method::POST)
        .uri(format!("http://{addr}/rpc"))
        .header(CONTENT_TYPE, APPLICATION_WRPC.to_string())
        .body(Full::new(body.freeze()))
        .unwrap();
    let (parts, body) = http_request(&http, req).await.unwrap();
    let body = String::from_utf8_lossy(&body);
    assert_eq!(parts.status, StatusCode::BAD_REQUEST, "{body}");
    assert_eq!(
        body,
        "failed to receive request: failed to decode value: varint overflows 64-bit integer"
    );

    let mut body = BytesMut::default();
    HeaderEncoder
        .encode(
            HeaderRef {
                instance: LEDGER_BLOCK_INSTANCE,
                name: "get-block",
            },
            &mut body,
        )
        .unwrap();
    for _ in 0..2 {
        FrameEncoder
            .encode(
                FrameRef {
                    path: &[],
                    data: &[0],
                },
                &mut body,
            )
            .unwrap();
    }
    let req = http::Request::builder()
        .method(Method::POST)
        .uri(format!("http://{addr}/rpc"))
        .header(CONTENT_TYPE, APPLICATION_WRPC.to_string())
        .body(Full::new(body.freeze()))
        .unwrap();
    let (parts, body) = http_request(&http, req).await.unwrap();
    let body = String::from_utf8_lossy(&body);
    assert_eq!(parts.status, StatusCode::BAD_REQUEST, "{body}");
    assert_eq!(
        body,
        "failed to receive request: received data after value end"
    );

    let height = client.block_height().await.unwrap();
    assert_eq!(height, 0);

    let name = client.get_network().await.unwrap();
    assert_eq!(name, NETWORK);

    let nonce = client.get_admin_nonce().await.unwrap();
    assert_eq!(nonce, 0);
    let balance = client
        .get_account_balance(&ADMIN.verifying_key())
        .await
        .unwrap();
    assert_eq!(balance, None);
    let nonce = client
        .get_account_nonce(&ADMIN.verifying_key())
        .await
        .unwrap();
    assert_eq!(nonce, None);

    let block = client.get_block(0).await.unwrap();
    assert_eq!(block, None);
    let block = client.get_block(1).await.unwrap();
    assert_eq!(block, None);

    let score_publish_envelope = build_publish_envelope(
        ADMIN.clone(),
        NETWORK,
        starstream_ledger::Publish {
            nonce: 1,
            wasm: SCORE_WASM.clone(),
        },
    )
    .unwrap();
    let score_publish_req = build_contract_publish_request(
        &api_base,
        ADMIN.clone(),
        NETWORK,
        starstream_ledger::Publish {
            nonce: 1,
            wasm: SCORE_WASM.clone(),
        },
    )
    .unwrap();

    let (http::response::Parts { status, .. }, body) =
        http_request(&http, score_publish_req.clone())
            .await
            .unwrap();
    let body = String::from_utf8_lossy(&body);
    assert_eq!(status, StatusCode::PAYMENT_REQUIRED, "{body}");
    assert_eq!(
        body,
        "account ID `2152f8d19b791d24453242e15f2eab6cb7cffa7b6a5ed30097960e069881db12` not found"
    );

    let protected = HeaderBuilder::new()
        .algorithm(iana::Algorithm::EdDSA)
        .key_id(ADMIN.verifying_key().to_bytes().into())
        .add_critical(iana::HeaderParameter::Alg)
        .build();
    let crit_envelope = build_sign1_envelope(protected, Vec::default());
    let (status, body) = post_envelope(&http, addr, crit_envelope).await;
    assert_eq!(status, StatusCode::BAD_REQUEST, "{body}");
    assert_eq!(body, "envelope must not contain critical headers");

    let score_publish_cost = score_publish_envelope.len();
    let balance = score_publish_cost.saturating_sub(1000);

    client
        .fund(
            ADMIN.clone(),
            NETWORK,
            1,
            &ADMIN.verifying_key(),
            balance as _,
        )
        .await
        .unwrap();

    let height = client.block_height().await.unwrap();
    assert_eq!(height, 1);

    let nonce = client.get_admin_nonce().await.unwrap();
    assert_eq!(nonce, 1);
    let got = client
        .get_account_balance(&ADMIN.verifying_key())
        .await
        .unwrap();
    assert_eq!(got, Some(balance as _));
    let nonce = client
        .get_account_nonce(&ADMIN.verifying_key())
        .await
        .unwrap();
    assert_eq!(nonce, Some(0));

    let fund_envelope = build_fund_envelope(
        ADMIN.clone(),
        NETWORK,
        starstream_ledger::Fund {
            nonce: 1,
            account: ADMIN.verifying_key().to_bytes(),
            amount: balance as _,
        },
    )
    .unwrap();
    let block = client.get_block(0).await.unwrap();
    assert_eq!(block, Some(vec![Bytes::from(fund_envelope)]));

    let req = build_fund_request(
        &api_base,
        ADMIN.clone(),
        NETWORK,
        starstream_ledger::Fund {
            nonce: 1,
            account: ADMIN.verifying_key().to_bytes(),
            amount: balance as _,
        },
    )
    .unwrap();
    let (http::response::Parts { status, .. }, body) = http_request(&http, req).await.unwrap();
    let body = String::from_utf8_lossy(&body);
    assert_eq!(status, StatusCode::CONFLICT, "{body}");
    assert_eq!(body, "nonce must be higher than 1, got 1");

    let (http::response::Parts { status, .. }, body) =
        http_request(&http, score_publish_req).await.unwrap();
    let body = String::from_utf8_lossy(&body);
    assert_eq!(status, StatusCode::PAYMENT_REQUIRED, "{body}");
    assert_eq!(
        body,
        format!(
            "balance insufficient, required at least {score_publish_cost}, available {balance}"
        )
    );
    let nonce = client
        .get_account_nonce(&ADMIN.verifying_key())
        .await
        .unwrap();
    assert_eq!(nonce, Some(0));

    client
        .fund(
            ADMIN.clone(),
            NETWORK,
            2,
            &ADMIN.verifying_key(),
            (score_publish_cost - balance) as _,
        )
        .await
        .unwrap();

    let req = build_contract_publish_request(
        &api_base,
        ADMIN.clone(),
        NETWORK,
        starstream_ledger::Publish {
            nonce: 1,
            wasm: Box::from(*b"not wasm"),
        },
    )
    .unwrap();
    let (http::response::Parts { status, .. }, body) = http_request(&http, req).await.unwrap();
    let body = String::from_utf8_lossy(&body);
    assert_eq!(status, StatusCode::BAD_REQUEST, "{body}");
    assert!(body.starts_with("invalid Wasm: "), "{body}");

    let digest = client
        .publish_contract(ADMIN.clone(), NETWORK, 1, SCORE_WASM.clone())
        .await
        .unwrap();
    assert_eq!(digest, *SCORE_WASM_DIGEST);

    let req = build_contract_publish_request(
        &api_base,
        ADMIN.clone(),
        NETWORK,
        starstream_ledger::Publish {
            nonce: 1,
            wasm: wat::parse_str("(component (core module))").unwrap().into(),
        },
    )
    .unwrap();
    let (http::response::Parts { status, .. }, body) = http_request(&http, req).await.unwrap();
    let body = String::from_utf8_lossy(&body);
    assert_eq!(status, StatusCode::CONFLICT, "{body}");
    assert_eq!(body, "nonce must be higher than 1, got 1");

    let wasm = client.get_contract(*SCORE_WASM_DIGEST).await.unwrap();
    let wasm = wasm.unwrap();
    assert_eq!(wasm, SCORE_WASM.as_ref());

    let score_publish_envelope = build_publish_envelope(
        ADMIN.clone(),
        NETWORK,
        starstream_ledger::Publish {
            nonce: 1,
            wasm: SCORE_WASM.clone(),
        },
    )
    .unwrap();

    let envelope = client
        .get_contract_envelope(&SCORE_WASM_DIGEST)
        .await
        .unwrap();
    assert_eq!(envelope.unwrap(), score_publish_envelope);

    let req = build_contract_get_request(&api_base, &SCORE_WASM_DIGEST, None).unwrap();
    let (
        http::response::Parts {
            status, headers, ..
        },
        body,
    ) = http_request(&http, req).await.unwrap();
    assert_eq!(status, StatusCode::OK, "{}", String::from_utf8_lossy(&body));
    assert_eq!(body, score_publish_envelope);
    assert_eq!(
        headers.get(VARY).map(|v| v.as_bytes()),
        Some(b"accept".as_slice())
    );
    assert_eq!(
        headers.get(X_CONTENT_TYPE_OPTIONS).map(|v| v.as_bytes()),
        Some(b"nosniff".as_slice())
    );

    let height = client.block_height().await.unwrap();
    assert_eq!(height, 3);

    let nonce = client.get_admin_nonce().await.unwrap();
    assert_eq!(nonce, 2);
    let balance = client
        .get_account_balance(&ADMIN.verifying_key())
        .await
        .unwrap();
    assert_eq!(balance, Some(0));
    let nonce = client
        .get_account_nonce(&ADMIN.verifying_key())
        .await
        .unwrap();
    assert_eq!(nonce, Some(1));

    let block = client.get_block(2).await.unwrap();
    assert_eq!(block, Some(vec![Bytes::from(score_publish_envelope)]));
    let block = client.get_block(3).await.unwrap();
    assert_eq!(block, None);

    let score_contract = compile_contract(
        &client,
        client.engine(),
        client.wizer(),
        &SCORE_WASM,
        &SCORE_WASM_DIGEST,
        &mut HashMap::default(),
    )
    .await
    .unwrap();
    let score_example_export = score_contract.get_coordination_script("example").unwrap();
    let mut utxos = Vec::default();
    let Transaction {
        inputs,
        outputs,
        events,
        required_signers,
        proof,
        ..
    } = client
        .call_coordination_script(
            &mut Store::new(
                client.engine(),
                starstream_ledger::client::runtime::Ctx::default(),
            ),
            &score_contract,
            &SCORE_WASM,
            &score_example_export,
            &mut HashMap::default(),
            Vec::default(),
            admin_nonce(3),
            &mut [],
            &mut utxos,
            None,
        )
        .await
        .unwrap();
    assert_eq!(inputs, []);
    let [
        TransactionOutput {
            ref contract,
            ref instance,
            ref methods,
            ref storage,
            ..
        },
    ] = *outputs
    else {
        panic!("invalid outputs: {outputs:?}");
    };
    assert_eq!(*contract, *SCORE_WASM_DIGEST);
    assert_eq!(instance.as_ref(), "score-progress");
    assert_eq!(*methods, *SCORE_EXAMPLE_METHODS);
    assert_eq!(events, []);
    assert_eq!(proof.as_ref(), [0; 0]);
    assert_eq!(storage.as_ref(), score_progress_utxo_storage_buf);

    let err = client
        .transact(
            ADMIN.clone(),
            NETWORK,
            Transaction {
                inputs,
                outputs: outputs.clone(),
                events: events.clone(),
                required_signers: required_signers.clone(),
                proof: proof.clone(),
                nonces: BTreeMap::default(),
            },
        )
        .await
        .expect_err("signers without a nonce must be rejected");
    assert_eq!(
        err.to_string(),
        format!(
            "signer `{}` has no nonce",
            hex::encode(ADMIN.verifying_key().as_bytes())
        )
    );

    let setup_outputs = [
        outputs[0].clone(),
        TransactionOutput {
            coroutine: CoroutineId {
                index: 1,
                ..outputs[0].coroutine
            },
            ..outputs[0].clone()
        },
    ];
    let setup = client
        .transact(
            ADMIN.clone(),
            NETWORK,
            Transaction {
                inputs: Vec::default(),
                outputs: setup_outputs.to_vec(),
                events: events.clone(),
                required_signers: required_signers.clone(),
                proof: proof.clone(),
                nonces: admin_nonce(3),
            },
        )
        .await
        .unwrap();
    let height = client.block_height().await.unwrap();
    assert_eq!(height, 4);

    let err = client
        .transact(
            ADMIN.clone(),
            NETWORK,
            Transaction {
                inputs: vec![
                    TransactionInput::new(setup, 0),
                    TransactionInput::new(setup, 0),
                ],
                outputs: outputs.clone(),
                events: events.clone(),
                required_signers: required_signers.clone(),
                proof: proof.clone(),
                nonces: admin_nonce(4),
            },
        )
        .await
        .expect_err("duplicate inputs must be rejected");
    assert_eq!(err.to_string(), "duplicate input");

    let outputs = vec![TransactionOutput {
        coroutine: CoroutineId {
            seed: coroutine_seed(&admin_nonce(4)),
            index: 0,
        },
        ..outputs[0].clone()
    }];
    let tx = Transaction {
        inputs: vec![TransactionInput::new(setup, 0)],
        outputs: outputs.clone(),
        events,
        required_signers,
        proof,
        nonces: admin_nonce(4),
    };
    let tx_cbor = minicbor::to_vec(&tx).unwrap();
    let tx_digest: [u8; 32] = Sha256::digest(&tx_cbor).into();
    let digest = client
        .transact(ADMIN.clone(), NETWORK, tx.clone())
        .await
        .unwrap();
    assert_eq!(digest, tx_digest);
    let height = client.block_height().await.unwrap();
    assert_eq!(height, 5);
    let got = client.get_transaction(tx_digest).await.unwrap();
    assert_eq!(got.unwrap(), tx);
    let tip = client
        .get_coroutine_tip(setup_outputs[0].coroutine)
        .await
        .unwrap();
    assert_eq!(tip, None);
    let tip = client
        .get_coroutine_tip(outputs[0].coroutine)
        .await
        .unwrap();
    assert_eq!(tip, Some(TransactionInput::new(tx_digest, 0)));

    let envelope = client.get_transaction_envelope(&tx_digest).await.unwrap();
    let envelope = envelope.unwrap();
    let req = build_transaction_get_request(&api_base, &tx_digest, None).unwrap();
    let (
        http::response::Parts {
            status, headers, ..
        },
        body,
    ) = http_request(&http, req).await.unwrap();
    assert_eq!(status, StatusCode::OK, "{}", String::from_utf8_lossy(&body));
    assert_eq!(body, envelope);
    assert_eq!(
        headers.get(CONTENT_TYPE).map(|v| v.as_bytes()),
        Some(APPLICATION_COSE.to_string().as_bytes())
    );

    let req = http::Request::builder()
        .method(Method::HEAD)
        .uri(format!(
            "http://{addr}/transactions/{}",
            encode_digest(&tx_digest)
        ))
        .body(Full::default())
        .unwrap();
    let (
        http::response::Parts {
            status, headers, ..
        },
        body,
    ) = http_request(&http, req).await.unwrap();
    assert_eq!(status, StatusCode::OK, "{}", String::from_utf8_lossy(&body));
    assert!(body.is_empty());
    assert_eq!(
        headers.get(CONTENT_LENGTH).map(|v| v.as_bytes()),
        Some(envelope.len().to_string().as_bytes())
    );

    let err = client
        .transact(
            ADMIN.clone(),
            NETWORK,
            Transaction {
                outputs: Vec::default(),
                ..tx.clone()
            },
        )
        .await
        .expect_err("used nonces must be rejected");
    assert_eq!(
        err.to_string(),
        format!(
            "nonce of `{}` must be higher than 4, got 4",
            hex::encode(ADMIN.verifying_key().as_bytes())
        )
    );

    let err = client
        .transact(
            ADMIN.clone(),
            NETWORK,
            Transaction {
                outputs: Vec::default(),
                nonces: admin_nonce(5),
                ..tx
            },
        )
        .await
        .expect_err("spent inputs must be rejected");
    assert_eq!(err.to_string(), "input not found");

    let req = http::Request::builder()
        .uri(format!("http://{addr}/rpc"))
        .body(Full::default())
        .unwrap();
    let (parts, body) = http_request(&http, req).await.unwrap();
    assert_eq!(parts.status, StatusCode::OK);
    assert_eq!(
        parts.headers.get(CONTENT_TYPE).unwrap(),
        "text/plain; charset=UTF-8"
    );
    assert_eq!(body, include_str!("../wit/ledger.wit"));

    let rx = client
        .call_utxo_method(&TransactionInput::new(setup, 1), "get-chips", &[])
        .await
        .expect("unspent output must remain callable");
    assert_eq!(rx, [42].as_slice());

    let rx = client
        .call_utxo_method(&TransactionInput::new(tx_digest, 0), "get-chips", &[])
        .await
        .expect("transaction output must be callable");
    assert_eq!(rx, [42].as_slice());

    let mut tx = Transaction {
        inputs: vec![TransactionInput::new(setup, 1)],
        outputs,
        events: Vec::default(),
        proof: Box::default(),
        nonces: admin_nonce(5),
        required_signers: Default::default(),
    };
    for output in &mut tx.outputs {
        output.input = Some(1);
    }
    let err = client
        .transact(ADMIN.clone(), NETWORK, tx.clone())
        .await
        .expect_err("outputs must continue existing inputs");
    assert_eq!(
        err.to_string(),
        "output continues input 1, which does not exist"
    );
    for output in &mut tx.outputs {
        output.input = Some(0);
        output.coroutine = setup_outputs[1].coroutine;
    }
    let mut moved = tx.clone();
    for output in &mut moved.outputs {
        output.instance = "other".into();
    }
    let err = client
        .transact(ADMIN.clone(), NETWORK, moved)
        .await
        .expect_err("outputs must keep the coroutine of their input");
    assert_eq!(
        err.to_string(),
        "output continues input 0 with a different contract, instance or coroutine"
    );
    let tx_digest: [u8; 32] = Sha256::digest(minicbor::to_vec(&tx).unwrap()).into();
    let tx_payload = minicbor::to_vec(Envelope {
        network: NETWORK.into(),
        message: Message::Transaction(tx.clone()),
    })
    .unwrap();
    let protected = admin_protected_header();
    let tx_envelope = build_sign1_envelope(protected, tx_payload);
    let (status, body) = post_envelope(&http, addr, tx_envelope).await;
    assert_eq!(status, StatusCode::CREATED, "{body}");
    let got = client.get_transaction(tx_digest).await.unwrap();
    assert_eq!(got.unwrap(), tx);
    let tip = client
        .get_coroutine_tip(setup_outputs[1].coroutine)
        .await
        .unwrap();
    assert_eq!(tip, Some(TransactionInput::new(tx_digest, 0)));

    shutdown.notify_one();
    ledger.await.expect("ledger task panicked")
}

struct NoopClient;

impl Client for NoopClient {
    async fn get_contract(&self, _: [u8; 32]) -> anyhow::Result<Bytes> {
        bail!("unexpected contract lookup")
    }

    async fn get_input_utxo(&self, _: &TransactionInput) -> anyhow::Result<TransactionOutput> {
        bail!("unexpected UTXO lookup")
    }
}

/// Serve a ledger with the admin account funded.
async fn serve() -> (
    starstream_ledger::client::http::tcp::Client<HttpConnector>,
    Arc<tokio::sync::Notify>,
    tokio::task::JoinHandle<()>,
) {
    let mut engine_config = wasmtime::Config::default();
    starstream_ledger::server::configure_wasmtime(&mut engine_config);
    let engine = wasmtime::Engine::new(&engine_config).unwrap();
    let ledger = Ledger::new(
        engine,
        128,
        1_000_000,
        false,
        NETWORK,
        ADMIN.verifying_key(),
        stream::empty(),
        CardanoCtx::default(),
    )
    .await
    .unwrap();
    let ledger = Arc::new(ledger);
    let (lis, addr) = bind_tcp_listener().await.unwrap();
    let (ledger, shutdown) = ledger.serve_http(lis, Duration::from_secs(30));
    let ledger = tokio::spawn(ledger);

    let http = hyper_util::client::legacy::Client::builder(TokioExecutor::new());
    let api_base = Uri::from_str(&format!("http://{addr}")).unwrap();
    let client = ClientBuilder::from_hyper(http, HttpConnector::new(), api_base).build();
    client
        .fund(ADMIN.clone(), NETWORK, 1, &ADMIN.verifying_key(), 1 << 20)
        .await
        .unwrap();

    (client, shutdown, ledger)
}

#[tokio::test]
async fn attached_tokens() {
    let wasm = common::runtime::compile_contract(&format!(
        "{}
script fn create() {{
    let holder = Holder::new();
    let t = MyToken::my_mint();
    t.attach(holder);
}}

script fn keep(holder: Holder) {{ }}

script fn create_two() {{
    let first = Holder::new();
    let second = Holder::new();
    let t = MyToken::my_mint();
    t.attach(second);
    let u = MyToken::my_mint();
    u.attach(first);
}}

script fn attach_twice() {{
    let t = MyToken::my_mint();
    t.attach(Holder::new());
    t.attach(Holder::new());
}}

script fn drop_minted() {{
    let t = MyToken::my_mint();
}}

abi Mint {{
    fn mint();
}}

utxo Minter {{
    main fn new() {{
        yield(Mint);
    }}

    impl Mint {{
        fn mint() {{
            let t = MyToken::my_mint();
            t.attach(Holder::new());
        }}
    }}
}}

script fn create_minter() {{
    Minter::new();
}}

script fn mint(minter: Minter) {{
    minter.mint();
}}
",
        include_str!("../../starstream-to-wasm/tests/inputs/token_attach.star")
    ))
    .unwrap();
    let digest: [u8; 32] = Sha256::digest(&wasm).into();

    let mut engine_config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut engine_config);
    let engine = wasmtime::Engine::new(&engine_config).unwrap();
    let wizer = wasmtime_wizer::Wizer::new();
    let mut imports = HashMap::default();
    let contract = compile_contract(&NoopClient, &engine, &wizer, &wasm, &digest, &mut imports)
        .await
        .unwrap();
    let create = contract.get_coordination_script("create").unwrap();
    let (tx, ..) = call_coordination_script(
        &mut Store::new(&engine, starstream_ledger::client::runtime::Ctx::default()),
        &NoopClient,
        &wizer,
        &contract,
        &wasm,
        &create,
        &mut imports,
        Vec::default(),
        admin_nonce(3),
        &mut [],
        &mut Vec::default(),
        None,
    )
    .await
    .unwrap();
    let [ref output] = *tx.outputs else {
        panic!("invalid outputs: {:?}", tx.outputs);
    };
    let mut tokens = [TransactionToken {
        contract: digest,
        instance: "my-token".into(),
        storage: Box::from([1]),
        origin: TokenOrigin::Minted(0),
    }];
    assert_eq!(output.tokens, tokens);

    let create_two = contract.get_coordination_script("create-two").unwrap();
    let (mut two, ..) = call_coordination_script(
        &mut Store::new(&engine, starstream_ledger::client::runtime::Ctx::default()),
        &NoopClient,
        &wizer,
        &contract,
        &wasm,
        &create_two,
        &mut imports,
        Vec::default(),
        admin_nonce(3),
        &mut [],
        &mut Vec::default(),
        None,
    )
    .await
    .unwrap();
    let origins: Vec<_> = two
        .outputs
        .iter()
        .flat_map(|output| output.tokens.iter().map(|token| token.origin.clone()))
        .collect();
    assert_eq!(origins, [TokenOrigin::Minted(1), TokenOrigin::Minted(0)]);

    let burn_wasm = common::runtime::compile_contract(&format!(
        "{}
utxo Holder {{
    main fn new() {{
        yield();
    }}
}}

script fn burn_first() {{
    let t = MyToken::my_mint();
    let u = MyToken::my_mint();
    t.my_burn();
    u.attach(Holder::new());
}}
",
        include_str!("../../starstream-to-wasm/tests/inputs/token_mint_burn.star")
    ))
    .unwrap();
    let burn_digest: [u8; 32] = Sha256::digest(&burn_wasm).into();
    let burn_contract = compile_contract(
        &NoopClient,
        &engine,
        &wizer,
        &burn_wasm,
        &burn_digest,
        &mut imports,
    )
    .await
    .unwrap();
    let burn_first = burn_contract.get_coordination_script("burn-first").unwrap();
    let (burned, ..) = call_coordination_script(
        &mut Store::new(&engine, starstream_ledger::client::runtime::Ctx::default()),
        &NoopClient,
        &wizer,
        &burn_contract,
        &burn_wasm,
        &burn_first,
        &mut imports,
        Vec::default(),
        BTreeMap::default(),
        &mut [],
        &mut Vec::default(),
        None,
    )
    .await
    .unwrap();
    let [ref output] = *burned.outputs else {
        panic!("invalid outputs: {:?}", burned.outputs);
    };
    let [ref token] = *output.tokens else {
        panic!("invalid tokens: {:?}", output.tokens);
    };
    assert_eq!(token.origin, TokenOrigin::Minted(1));

    let attach_twice = contract.get_coordination_script("attach-twice").unwrap();
    let Err(err) = call_coordination_script(
        &mut Store::new(&engine, starstream_ledger::client::runtime::Ctx::default()),
        &NoopClient,
        &wizer,
        &contract,
        &wasm,
        &attach_twice,
        &mut imports,
        Vec::default(),
        BTreeMap::default(),
        &mut [],
        &mut Vec::default(),
        None,
    )
    .await
    else {
        panic!("attaching a token twice succeeded");
    };
    assert!(
        format!("{err:?}").contains("token is already attached to a UTXO"),
        "{err:?}"
    );

    let drop_minted = contract.get_coordination_script("drop-minted").unwrap();
    let Err(err) = call_coordination_script(
        &mut Store::new(&engine, starstream_ledger::client::runtime::Ctx::default()),
        &NoopClient,
        &wizer,
        &contract,
        &wasm,
        &drop_minted,
        &mut imports,
        Vec::default(),
        BTreeMap::default(),
        &mut [],
        &mut Vec::default(),
        None,
    )
    .await
    else {
        panic!("dropping an unattached token succeeded");
    };
    assert!(
        format!("{err:?}").contains("minted `my-token` token must be attached to a UTXO or burned"),
        "{err:?}"
    );

    let (client, shutdown, ledger) = serve().await;
    client
        .publish_contract(ADMIN.clone(), NETWORK, 2, wasm.clone())
        .await
        .unwrap();
    two.outputs[0].tokens[0].origin = TokenOrigin::Minted(0);
    let err = client
        .transact(ADMIN.clone(), NETWORK, two)
        .await
        .unwrap_err();
    assert_eq!(err.to_string(), "token mint index 0 is used more than once");
    let transaction = client.transact(ADMIN.clone(), NETWORK, tx).await.unwrap();
    let input = TransactionInput::new(transaction, 0);
    let mut imports = HashMap::default();
    let contract = compile_contract(
        &client,
        client.engine(),
        client.wizer(),
        &wasm,
        &digest,
        &mut imports,
    )
    .await
    .unwrap();
    let keep = contract.get_coordination_script("keep").unwrap();
    let tx = client
        .call_coordination_script(
            &mut Store::new(
                client.engine(),
                starstream_ledger::client::runtime::Ctx::default(),
            ),
            &contract,
            &wasm,
            &keep,
            &mut imports,
            vec![CoordinationScriptArg::Utxo(input.clone())],
            admin_nonce(4),
            &mut [],
            &mut Vec::default(),
            None,
        )
        .await
        .unwrap();
    let [ref output] = *tx.outputs else {
        panic!("invalid outputs: {:?}", tx.outputs);
    };
    assert_eq!(output.input, Some(0));
    let id = TokenId {
        transaction: input.transaction,
        index: 0,
    };
    tokens[0].origin = TokenOrigin::Carried(id.clone());
    assert_eq!(output.tokens, tokens);

    let mut dropped = tx.clone();
    dropped.outputs[0].tokens.clear();
    let err = client
        .transact(ADMIN.clone(), NETWORK, dropped)
        .await
        .unwrap_err();
    assert_eq!(
        err.to_string(),
        "tokens attached to input 0 are not carried over"
    );

    let mut duplicated = tx.clone();
    duplicated.outputs[0].tokens.push(tokens[0].clone());
    let err = client
        .transact(ADMIN.clone(), NETWORK, duplicated)
        .await
        .unwrap_err();
    assert_eq!(
        err.to_string(),
        format!("token `{id}` is not attached to an input or is carried over more than once")
    );

    let digest = client
        .transact(ADMIN.clone(), NETWORK, tx.clone())
        .await
        .unwrap();
    let got = client.get_transaction(digest).await.unwrap();
    assert_eq!(got, Some(tx));
    let coroutine = client.get_token_coroutine(&id).await.unwrap();
    assert_eq!(
        coroutine,
        Some(CoroutineId {
            seed: coroutine_seed(&admin_nonce(3)),
            index: 0,
        })
    );

    let create_minter = contract.get_coordination_script("create-minter").unwrap();
    let tx = client
        .call_coordination_script(
            &mut Store::new(
                client.engine(),
                starstream_ledger::client::runtime::Ctx::default(),
            ),
            &contract,
            &wasm,
            &create_minter,
            &mut imports,
            Vec::default(),
            admin_nonce(5),
            &mut [],
            &mut Vec::default(),
            None,
        )
        .await
        .unwrap();
    let digest = client.transact(ADMIN.clone(), NETWORK, tx).await.unwrap();
    let mint = contract.get_coordination_script("mint").unwrap();
    let tx = client
        .call_coordination_script(
            &mut Store::new(
                client.engine(),
                starstream_ledger::client::runtime::Ctx::default(),
            ),
            &contract,
            &wasm,
            &mint,
            &mut imports,
            vec![CoordinationScriptArg::Utxo(TransactionInput::new(
                digest, 0,
            ))],
            admin_nonce(6),
            &mut [],
            &mut Vec::default(),
            None,
        )
        .await
        .unwrap();
    tokens[0].origin = TokenOrigin::Minted(0);
    assert_eq!(tx.outputs[1].tokens, tokens);
    let digest = client.transact(ADMIN.clone(), NETWORK, tx).await.unwrap();
    let id = TokenId {
        transaction: digest,
        index: 0,
    };
    let coroutine = client.get_token_coroutine(&id).await.unwrap();
    assert_eq!(
        coroutine,
        Some(CoroutineId {
            seed: coroutine_seed(&admin_nonce(6)),
            index: 0,
        })
    );

    shutdown.notify_one();
    ledger.await.expect("ledger task panicked")
}

#[tokio::test]
async fn rpc_trap() {
    let wasm = common::runtime::compile_contract(
        r#"
abi Spin {
    fn get() -> u64;
    fn spin();
    fn fail();
}

utxo Spinner {
    storage {
        let mut n: u64;
    }

    main fn new() {
        yield(Spin);
    }

    impl Spin {
        fn get() -> u64 {
            return n;
        }
        fn spin() {
            while (true) {}
        }
        fn fail() {
            error;
        }
    }
}

script fn create() {
    Spinner::new();
}
"#,
    )
    .unwrap();

    let mut engine_config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut engine_config);
    let engine = wasmtime::Engine::new(&engine_config).unwrap();
    let wizer = wasmtime_wizer::Wizer::new();
    let mut imports = HashMap::default();
    let digest = Sha256::digest(&wasm).into();
    let contract = compile_contract(&NoopClient, &engine, &wizer, &wasm, &digest, &mut imports)
        .await
        .unwrap();
    let create = contract.get_coordination_script("create").unwrap();
    let (tx, ..) = call_coordination_script(
        &mut Store::new(&engine, starstream_ledger::client::runtime::Ctx::default()),
        &NoopClient,
        &wizer,
        &contract,
        &wasm,
        &create,
        &mut imports,
        Vec::default(),
        admin_nonce(3),
        &mut [],
        &mut Vec::default(),
        None,
    )
    .await
    .unwrap();
    let (client, shutdown, ledger) = serve().await;
    client
        .publish_contract(ADMIN.clone(), NETWORK, 2, wasm)
        .await
        .unwrap();
    let digest = client.transact(ADMIN.clone(), NETWORK, tx).await.unwrap();

    let input = TransactionInput::new(digest, 0);
    let err = client
        .call_utxo_method(&input, "spin", &[])
        .await
        .expect_err("non-terminating method must run out of fuel");
    assert_eq!(
        err.root_cause().to_string(),
        "HTTP request failed with status `422 Unprocessable Entity`: execution trapped: wasm trap: all fuel consumed by WebAssembly"
    );

    let err = client
        .call_utxo_method(&input, "fail", &[])
        .await
        .expect_err("`error` must trap");
    assert_eq!(
        err.root_cause().to_string(),
        "HTTP request failed with status `422 Unprocessable Entity`: execution trapped: wasm trap: wasm `unreachable` instruction executed"
    );

    let rx = client
        .call_utxo_method(&input, "get", &[])
        .await
        .expect("ledger must keep serving after a trap");
    assert_eq!(rx, [0].as_slice());

    shutdown.notify_one();
    ledger.await.expect("ledger task panicked")
}

#[tokio::test]
async fn initial_envelopes() {
    let mut engine_config = wasmtime::Config::default();
    starstream_ledger::server::configure_wasmtime(&mut engine_config);
    let engine = wasmtime::Engine::new(&engine_config).unwrap();
    let new = async |blocks: Vec<Vec<Bytes>>| {
        Ledger::new(
            engine.clone(),
            128,
            1_000_000,
            false,
            NETWORK,
            ADMIN.verifying_key(),
            stream::iter(blocks.into_iter().map(Ok)),
            CardanoCtx::default(),
        )
        .await
    };
    let fund = |nonce, amount| {
        let envelope = build_fund_envelope(
            ADMIN.clone(),
            NETWORK,
            Fund {
                nonce,
                account: ADMIN.verifying_key().to_bytes(),
                amount,
            },
        )
        .unwrap();
        Bytes::from(envelope)
    };

    let first = fund(1, 1);
    let Err(err) = new(vec![vec![first.clone(), first.clone()]]).await else {
        panic!("a rejected envelope must be rejected")
    };
    assert_eq!(
        format!("{err:#}"),
        "failed to admit envelope 1 of block 0: nonce must be higher than 1, got 1"
    );

    let second = fund(2, 2);
    let third = fund(3, 3);
    let Ok(ledger) = new(vec![
        vec![first.clone(), second.clone()],
        vec![third.clone()],
    ])
    .await
    else {
        panic!("valid envelopes must be admitted")
    };
    let ledger = Arc::new(ledger);
    let (lis, addr) = bind_tcp_listener().await.unwrap();
    let (ledger, shutdown) = ledger.serve_http(lis, Duration::from_secs(30));
    let ledger = tokio::spawn(ledger);
    let http = hyper_util::client::legacy::Client::builder(TokioExecutor::new());
    let api_base = Uri::from_str(&format!("http://{addr}")).unwrap();
    let client = ClientBuilder::from_hyper(http, HttpConnector::new(), api_base).build();
    let height = client.block_height().await.unwrap();
    assert_eq!(height, 2);
    let block = client.get_block(0).await.unwrap();
    assert_eq!(block, Some(vec![first, second]));
    let block = client.get_block(1).await.unwrap();
    assert_eq!(block, Some(vec![third]));
    let balance = client
        .get_account_balance(&ADMIN.verifying_key())
        .await
        .unwrap();
    assert_eq!(balance, Some(6));

    shutdown.notify_one();
    ledger.await.expect("ledger task panicked")
}

#[tokio::test]
async fn stalled_connections_are_closed() {
    let mut engine_config = wasmtime::Config::default();
    starstream_ledger::server::configure_wasmtime(&mut engine_config);
    let engine = wasmtime::Engine::new(&engine_config).unwrap();
    let ledger = Ledger::new(
        engine,
        1,
        1_000_000,
        false,
        NETWORK,
        ADMIN.verifying_key(),
        stream::empty(),
        CardanoCtx::default(),
    )
    .await
    .unwrap();
    let ledger = Arc::new(ledger);
    let (lis, addr) = bind_tcp_listener().await.unwrap();
    let (ledger, shutdown) = ledger.serve_http(lis, Duration::from_millis(100));
    let ledger = tokio::spawn(ledger);

    let mut idle = tokio::net::TcpStream::connect(addr).await.unwrap();

    let http = hyper_util::client::legacy::Client::builder(TokioExecutor::new());
    let api_base = Uri::from_str(&format!("http://{addr}")).unwrap();
    let client = ClientBuilder::from_hyper(http, HttpConnector::new(), api_base).build();
    let height = tokio::time::timeout(Duration::from_secs(10), client.block_height())
        .await
        .expect("idle connection must be closed")
        .unwrap();
    assert_eq!(height, 0);

    let n = idle.read(&mut [0; 1]).await.unwrap();
    assert_eq!(n, 0, "idle connection must be closed");

    for content_type in [APPLICATION_COSE, APPLICATION_WRPC] {
        let mut slow = tokio::net::TcpStream::connect(addr).await.unwrap();
        slow.write_all(
            format!("POST /rpc HTTP/1.1\r\nHost: ledger\r\nContent-Type: {content_type}\r\nContent-Length: 1\r\n\r\n").as_bytes(),
        )
        .await
        .unwrap();
        let mut res = [0; 12];
        tokio::time::timeout(Duration::from_secs(10), slow.read_exact(&mut res))
            .await
            .expect("stalled request body must time out")
            .unwrap();
        assert_eq!(&res, b"HTTP/1.1 408", "{content_type}");
    }

    {
        let mut large = tokio::net::TcpStream::connect(addr).await.unwrap();
        large
            .write_all(
                format!("POST /rpc HTTP/1.1\r\nHost: ledger\r\nContent-Type: {APPLICATION_COSE}\r\nContent-Length: 16777217\r\n\r\n").as_bytes(),
            )
            .await
            .unwrap();
        let mut res = [0; 12];
        tokio::time::timeout(Duration::from_secs(10), large.read_exact(&mut res))
            .await
            .expect("oversized request body must be rejected")
            .unwrap();
        assert_eq!(&res, b"HTTP/1.1 413", "oversized");
    }

    let mut header = vec![wrpc::PROTOCOL];
    for s in [LEDGER_BLOCK_INSTANCE, "get-height"] {
        header.push(u8::try_from(s.len()).unwrap());
        header.extend_from_slice(s.as_bytes());
    }
    let mut slow = tokio::net::TcpStream::connect(addr).await.unwrap();
    slow.write_all(
        format!(
            "POST /rpc HTTP/1.1\r\nHost: ledger\r\nContent-Type: {APPLICATION_WRPC}\r\nContent-Length: {}\r\n\r\n",
            header.len() + 1
        )
        .as_bytes(),
    )
    .await
    .unwrap();
    slow.write_all(&header).await.unwrap();
    let mut res = [0; 12];
    tokio::time::timeout(Duration::from_secs(10), slow.read_exact(&mut res))
        .await
        .expect("stalled parameters must time out")
        .unwrap();
    assert_eq!(&res, b"HTTP/1.1 408", "parameters");

    shutdown.notify_one();
    ledger.await.expect("ledger task panicked")
}

#[tokio::test]
async fn rpc_get_utxo_wit() {
    let wasm = common::runtime::compile_contract(
        r#"
utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn new() {
        yield();
    }

    pub fn get() -> i64 {
        count
    }

    pub fn set(index: Option<i64>, transaction: Result<(i64, bool), u8>) { }
}
"#,
    )
    .unwrap();
    let digest: [u8; 32] = Sha256::digest(&wasm).into();
    let output = TransactionOutput {
        contract: digest,
        instance: "counter".into(),
        methods: Default::default(),
        storage: Box::default(),
        state: Vec::default(),
        input: None,
        coroutine: CoroutineId {
            seed: coroutine_seed(&admin_nonce(3)),
            index: 0,
        },
        tokens: Vec::default(),
    };
    let (client, shutdown, ledger) = serve().await;
    client
        .publish_contract(ADMIN.clone(), NETWORK, 2, wasm)
        .await
        .unwrap();
    let digest = client
        .transact(
            ADMIN.clone(),
            NETWORK,
            Transaction {
                inputs: Vec::default(),
                outputs: vec![output],
                events: Vec::default(),
                proof: Box::default(),
                nonces: admin_nonce(3),
                required_signers: Default::default(),
            },
        )
        .await
        .unwrap();

    let wit = client
        .get_utxo_wit(&TransactionInput::new(digest, 0), None)
        .await
        .unwrap();
    shutdown.notify_one();
    ledger.await.expect("ledger task panicked");

    assert_eq!(
        str::from_utf8(&wit).unwrap(),
        r#"package starstream:ledger;

interface utxo {
  get: func() -> s64;

  set: func(index: option<s64>, transaction: result<tuple<s64, bool>, u8>);
}

"#
    );
}

#[tokio::test]
async fn publish_unsupported_utxo_method() {
    let wasm = common::runtime::compile_contract(
        r#"
utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn new() {
        yield();
    }

    pub fn link(other: Utxo) { }
}
"#,
    )
    .unwrap();
    let (client, shutdown, ledger) = serve().await;

    let err = client
        .publish_contract(ADMIN.clone(), NETWORK, 2, wasm)
        .await
        .expect_err("publishing a UTXO method taking a UTXO must fail");
    shutdown.notify_one();
    ledger.await.expect("ledger task panicked");

    assert_eq!(
        err.to_string(),
        "failed to build contract WIT: parameter `other` of method `link` of UTXO instance `counter` has an unsupported type"
    );
}
