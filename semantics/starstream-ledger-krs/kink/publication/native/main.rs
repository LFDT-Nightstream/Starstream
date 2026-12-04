mod funding_authority;
mod score_outputs;
mod spinner_rpc;

use std::future::Future;
use std::io::Read as _;
use std::pin::Pin;
use std::task::{Context, Poll};

use anyhow::{Context as _, Result, ensure};
use bytes::Bytes;
use ed25519_dalek::SigningKey;
use futures::stream;
use http::{Request, Response, StatusCode, Uri, header::LOCATION};
use http_body_util::{BodyExt as _, Full, Limited};
use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};
use starstream_ledger::client::build_publish_envelope;
use starstream_ledger::client::http::{
    Transport, build_contract_get_request, build_contract_publish_request, build_fund_request,
    build_transaction_request, build_utxo_wit_request,
};
use starstream_ledger::server::Ledger;
use starstream_ledger::wrpc::{
    LEDGER_ACCOUNT_INSTANCE, LEDGER_ADMIN_INSTANCE, LEDGER_BLOCK_INSTANCE,
    LEDGER_TRANSACTION_INSTANCE,
    bindings::starstream::ledger::types::{GetError, Transaction as RpcTransaction},
};
use starstream_ledger::{
    APPLICATION_WASM, CardanoCtx, Fund, Publish, Transaction, TransactionInput, TransactionOutput,
    encode_digest,
};
use tower_service::Service;
use wasmparser::{Parser, Payload, Validator, WasmFeatures};
use wrpc::http::{Client, OutgoingParams};

const NETWORK: &str = "starstream:test";

fn exports(wasm: &[u8]) -> Result<Vec<String>> {
    Validator::new_with_features(WasmFeatures::default() | WasmFeatures::CM_IMPLEMENTS)
        .validate_all(wasm)?;
    let mut names = Vec::new();
    let mut depth = 0usize;
    for payload in Parser::new(0).parse_all(wasm) {
        match payload? {
            Payload::ModuleSection { .. } | Payload::ComponentSection { .. } => depth += 1,
            Payload::End(_) => depth = depth.saturating_sub(1),
            Payload::ComponentExportSection(exports) if depth == 0 => {
                for export in exports {
                    names.push(export?.name.name.to_owned());
                }
            }
            _ => {}
        }
    }
    Ok(names)
}

#[derive(Clone, Copy)]
struct LocalLedger<'a>(&'a Ledger);

impl<'a> Service<Request<OutgoingParams>> for LocalLedger<'a> {
    type Response = Response<Full<Bytes>>;
    type Error = anyhow::Error;
    type Future = Pin<Box<dyn Future<Output = Result<Self::Response, Self::Error>> + Send + 'a>>;
    fn poll_ready(&mut self, _cx: &mut Context<'_>) -> Poll<Result<(), Self::Error>> {
        Poll::Ready(Ok(()))
    }
    fn call(&mut self, request: Request<OutgoingParams>) -> Self::Future {
        let ledger = self.0;
        Box::pin(async move {
            let response = ledger.handle_http(request).await?;
            if response.status().is_success() {
                return Ok(response);
            }
            // Preserve the TCP client's status and error-body handling.
            let (parts, body) = response.into_parts();
            let status = parts.status;
            let Ok(body) = Limited::new(body, 1 << 16).collect().await else {
                anyhow::bail!("HTTP request failed with status `{status}`");
            };
            anyhow::bail!(
                "HTTP request failed with status `{status}`: {}",
                String::from_utf8_lossy(&body.to_bytes()),
            );
        })
    }
}

impl Transport for LocalLedger<'_> {
    type Wrpc = Self;

    fn wrpc(&self) -> Self::Wrpc {
        *self
    }

    async fn request(&self, req: Request<Full<Bytes>>) -> Result<(http::response::Parts, Bytes)> {
        let response = self.0.handle_http(req).await?;
        let (parts, body) = response.into_parts();
        Ok((parts, body.collect().await?.to_bytes()))
    }
}

fn output_snapshot(output: &TransactionOutput) -> Value {
    json!({
        "digest": hex::encode(output.contract), "instance": output.instance,
        "methods": output.methods.iter().map(|(a,b,c,d)| [a.to_string(),b.to_string(),c.to_string(),d.to_string()]).collect::<Vec<_>>(),
        "storage": hex::encode(&output.storage), "modules": output.state, "input": output.input,
    })
}

async fn rpc<P, R>(ledger: &Ledger, instance: &str, name: &str, args: P) -> Result<R>
where
    P: wrpc::Encode<Encoder: Send + 'static>,
    R: wrpc::Decode,
{
    let client = Client::new(Uri::from_static("/rpc"), LocalLedger(ledger));
    let (value, invocation) = client.invoke_local(instance, name, args).await?;
    invocation.await?;
    Ok(value)
}

async fn ledger_state(ledger: &Ledger, key: [u8; 32]) -> Result<Value> {
    let (height,): (u64,) = rpc(ledger, LEDGER_BLOCK_INSTANCE, "get-height", ()).await?;
    let (last_nonce,): (std::result::Result<u64, GetError>,) =
        rpc(ledger, LEDGER_ACCOUNT_INSTANCE, "get-nonce", (key,)).await?;
    let (balance,): (std::result::Result<u64, GetError>,) =
        rpc(ledger, LEDGER_ACCOUNT_INSTANCE, "get-balance", (key,)).await?;
    Ok(json!({ "height": height, "nonce": last_nonce?, "balance": balance? }))
}

async fn submit_publish(
    ledger: &Ledger,
    base: &Uri,
    signer: SigningKey,
    wasm: &[u8],
    nonce: u64,
) -> Result<(Response<Full<Bytes>>, Bytes)> {
    let publish = build_contract_publish_request(
        base,
        signer,
        NETWORK,
        Publish {
            nonce,
            wasm: wasm.into(),
        },
    )?;
    let (parts, body) = publish.into_parts();
    let envelope = body.collect().await?.to_bytes();
    let response = ledger
        .handle_http(Request::from_parts(parts, Full::new(envelope.clone())))
        .await?;
    Ok((response, envelope))
}

async fn submit_and_readback(
    ledger: &Ledger,
    base: &Uri,
    signer: SigningKey,
    transaction: Transaction,
) -> Result<([u8; 32], Transaction)> {
    let digest = transaction.digest()?;
    let request = build_transaction_request(base, signer, NETWORK, transaction.clone())?;
    let response = ledger.handle_http(request).await?;
    let status = response.status();
    let body = response.into_body().collect().await?.to_bytes();
    ensure!(
        status == StatusCode::CREATED && body == encode_digest(&digest).as_bytes(),
        "output lookup setup transaction failed: {status}: {}",
        String::from_utf8_lossy(&body),
    );
    let (decoded,): (std::result::Result<RpcTransaction, GetError>,) = rpc(
        ledger,
        LEDGER_TRANSACTION_INSTANCE,
        "get-transaction",
        (digest,),
    )
    .await?;
    let observed = Transaction::from(decoded?);
    ensure!(
        observed == transaction,
        "published transaction differs from the submitted transaction"
    );
    Ok((digest, observed))
}

fn observed_nonces(transaction: &Transaction) -> Vec<(String, u64)> {
    transaction
        .nonces
        .iter()
        .map(|(key, nonce)| (hex::encode(key), *nonce))
        .collect()
}

struct RpcLookup<'a> {
    instance: &'a str,
    contract: [u8; 32],
    index: u32,
    nonce: u64,
    spend: bool,
}

async fn read_rpc_for_new_output(
    ledger: &Ledger,
    base: &Uri,
    signer: SigningKey,
    lookup: RpcLookup<'_>,
) -> Result<Value> {
    let RpcLookup {
        contract,
        instance,
        index,
        nonce,
        spend,
    } = lookup;
    let transaction = Transaction {
        inputs: Vec::new(),
        outputs: vec![TransactionOutput {
            contract,
            instance: instance.into(),
            methods: Default::default(),
            storage: Box::default(),
            state: Vec::default(),
            input: None,
            tokens: Vec::default(),
        }],
        events: Vec::new(),
        proof: Box::default(),
        nonces: [(signer.verifying_key().to_bytes(), nonce)].into(),
        required_signers: Default::default(),
    };
    let (digest, observed) = submit_and_readback(ledger, base, signer.clone(), transaction).await?;
    let [output] = observed.outputs.as_slice() else {
        anyhow::bail!("expected exactly one published output");
    };
    let transaction = json!({
        "digest": hex::encode(digest), "contract": hex::encode(output.contract),
        "instance": output.instance,
        "nonces": observed_nonces(&observed),
    });
    let spend = if spend {
        let next_nonce = nonce.checked_add(1).context("spend nonce overflow")?;
        let spend = Transaction {
            inputs: vec![TransactionInput::new(digest, 0)],
            outputs: Vec::new(),
            events: Vec::new(),
            proof: Box::default(),
            nonces: [(signer.verifying_key().to_bytes(), next_nonce)].into(),
            required_signers: Default::default(),
        };
        let (spent_digest, observed) = submit_and_readback(ledger, base, signer, spend).await?;
        let [input] = observed.inputs.as_slice() else {
            anyhow::bail!("expected one spent reference");
        };
        Some(json!({
            "digest": hex::encode(spent_digest), "nonces": observed_nonces(&observed),
            "input": {"transaction": hex::encode(input.transaction), "index": input.index},
        }))
    } else {
        None
    };

    let reference = TransactionInput::new(digest, index);
    let text = ledger
        .handle_http(build_utxo_wit_request(base, &reference, None)?)
        .await?;
    let status = text.status();
    let text = text.into_body().collect().await?.to_bytes();
    let text = std::str::from_utf8(&text)?;
    if status != StatusCode::OK {
        return Ok(json!({
            "status": status.as_u16(), "error": text,
            "transaction": transaction, "spend": spend,
            "output": {"transaction": hex::encode(digest), "index": index},
        }));
    }
    let encoded = ledger
        .handle_http(build_utxo_wit_request(
            base,
            &reference,
            Some(APPLICATION_WASM),
        )?)
        .await?;
    ensure!(
        encoded.status() == StatusCode::OK,
        "no encoded RPC interface"
    );
    let encoded = encoded.into_body().collect().await?.to_bytes();
    Ok(json!({
        "status": status.as_u16(), "instance": instance, "wit": text,
        "encoded_wit": hex::encode(encoded), "transaction": transaction, "spend": spend,
        "output": {"transaction": hex::encode(digest), "index": index}
    }))
}

async fn original_score_fund(
    ledger: &Ledger,
    base: &Uri,
    admin: SigningKey,
    nonce: u64,
    amount: u64,
) -> Result<(StatusCode, Bytes, Bytes)> {
    let request = build_fund_request(
        base,
        admin.clone(),
        NETWORK,
        Fund {
            nonce,
            account: admin.verifying_key().to_bytes(),
            amount,
        },
    )?;
    let (parts, body) = request.into_parts();
    let envelope = body.collect().await?.to_bytes();
    let response = ledger
        .handle_http(Request::from_parts(parts, Full::new(envelope.clone())))
        .await?;
    let status = response.status();
    Ok((
        status,
        response.into_body().collect().await?.to_bytes(),
        envelope,
    ))
}

async fn score_publish_attempt(
    ledger: &Ledger,
    base: &Uri,
    admin: SigningKey,
    wasm: &[u8],
    nonce: u64,
) -> Result<Value> {
    score_publish_attempt_with_blocks(ledger, base, admin, wasm, nonce, None).await
}

async fn score_publish_attempt_with_blocks(
    ledger: &Ledger,
    base: &Uri,
    admin: SigningKey,
    wasm: &[u8],
    nonce: u64,
    seen: Option<&mut ObservedBlocks>,
) -> Result<Value> {
    let account = admin.verifying_key().to_bytes();
    let digest: [u8; 32] = Sha256::digest(wasm).into();
    let before = ledger_state(ledger, account).await?;
    let before_blocks = if let Some(seen) = &seen {
        Some(
            recorded_actions(
                ledger,
                before["height"].as_u64().context("invalid ledger height")?,
                seen,
            )
            .await?,
        )
    } else {
        None
    };
    let (response, envelope) = submit_publish(ledger, base, admin, wasm, nonce).await?;
    let status = response.status();
    let body = response.into_body().collect().await?.to_bytes();
    let after = ledger_state(ledger, account).await?;
    let after_blocks = if let Some(seen) = seen {
        if status == StatusCode::CREATED {
            seen.push((
                envelope.clone(),
                json!({"Published": {"digest": hex::encode(digest)}}),
            ));
        }
        Some(
            recorded_actions(
                ledger,
                after["height"].as_u64().context("invalid ledger height")?,
                seen,
            )
            .await?,
        )
    } else {
        None
    };
    let retrieved = ledger
        .handle_http(build_contract_get_request(
            base,
            &digest,
            Some(APPLICATION_WASM),
        )?)
        .await?;
    let lookup_status = retrieved.status().as_u16();
    let bytes = retrieved.into_body().collect().await?.to_bytes();
    let stored = if status == StatusCode::CREATED {
        ensure!(body == encode_digest(&digest).as_bytes());
        ensure!(lookup_status == 200 && bytes == wasm);
        let height = after["height"].as_u64().context("invalid ledger height")?;
        let last = height
            .checked_sub(1)
            .context("publication added no block")?;
        let (block,): (Option<Vec<Bytes>>,) =
            rpc(ledger, LEDGER_BLOCK_INSTANCE, "get-block", (last,)).await?;
        ensure!(block.as_deref() == Some(std::slice::from_ref(&envelope)));
        let (next,): (Option<Vec<Bytes>>,) =
            rpc(ledger, LEDGER_BLOCK_INSTANCE, "get-block", (height,)).await?;
        ensure!(next.is_none());
        let default = ledger
            .handle_http(build_contract_get_request(base, &digest, None)?)
            .await?;
        ensure!(default.status() == StatusCode::OK);
        ensure!(default.into_body().collect().await?.to_bytes() == envelope);
        Some(hex::encode(bytes))
    } else {
        ensure!(lookup_status == 404);
        None
    };
    Ok(json!({
        "status": status.as_u16(), "body": std::str::from_utf8(&body)?,
        "digest": hex::encode(digest), "component": stored,
        "requested": nonce, "fee": envelope.len(),
        "before": before, "after": after, "before_blocks": before_blocks, "after_blocks": after_blocks,
    }))
}

type ObservedBlocks = Vec<(Bytes, Value)>;

fn optional_account_value(value: std::result::Result<u64, GetError>) -> Result<Option<u64>> {
    match value {
        Ok(value) => Ok(Some(value)),
        Err(GetError::NotFound) => Ok(None),
        Err(error) => Err(error.into()),
    }
}

async fn recorded_actions(
    ledger: &Ledger,
    height: u64,
    seen: &ObservedBlocks,
) -> Result<Vec<Value>> {
    let (next,): (Option<Vec<Bytes>>,) =
        rpc(ledger, LEDGER_BLOCK_INSTANCE, "get-block", (height,)).await?;
    let (after,): (Option<Vec<Bytes>>,) =
        rpc(ledger, LEDGER_BLOCK_INSTANCE, "get-block", (height + 1,)).await?;
    ensure!(next.is_none() && after.is_none());
    let mut blocks = Vec::new();
    for index in 0..height {
        let (block,): (Option<Vec<Bytes>>,) =
            rpc(ledger, LEDGER_BLOCK_INSTANCE, "get-block", (index,)).await?;
        let block = block.context("block below the observed height missing")?;
        let [envelope] = block.as_slice() else {
            anyhow::bail!("expected one action in the block");
        };
        let (_, action) = seen
            .iter()
            .find(|(known, _)| known == envelope)
            .context("unexpected recorded envelope")?;
        blocks.push(action.clone());
    }
    Ok(blocks)
}

async fn funding_state(ledger: &Ledger, account: [u8; 32], seen: &ObservedBlocks) -> Result<Value> {
    let (height,): (u64,) = rpc(ledger, LEDGER_BLOCK_INSTANCE, "get-height", ()).await?;
    let (admin_nonce,): (u64,) = rpc(ledger, LEDGER_ADMIN_INSTANCE, "get-nonce", ()).await?;
    let (nonce,): (std::result::Result<u64, GetError>,) =
        rpc(ledger, LEDGER_ACCOUNT_INSTANCE, "get-nonce", (account,)).await?;
    let (balance,): (std::result::Result<u64, GetError>,) =
        rpc(ledger, LEDGER_ACCOUNT_INSTANCE, "get-balance", (account,)).await?;
    let view = match (
        optional_account_value(nonce)?,
        optional_account_value(balance)?,
    ) {
        (None, None) => None,
        (Some(nonce), Some(balance)) => {
            Some(json!({ "nonce": nonce, "balance": balance.to_string() }))
        }
        _ => anyhow::bail!("account balance and nonce availability differ"),
    };
    let blocks = recorded_actions(ledger, height, seen).await?;
    Ok(json!({ "account": view, "admin_nonce": admin_nonce, "blocks": blocks, "height": height }))
}

async fn capture_funding(
    ledger: &Ledger,
    base: &Uri,
    admin: &SigningKey,
    nonce: u64,
    amount: u64,
    seen: &mut ObservedBlocks,
) -> Result<Value> {
    let key = admin.verifying_key().to_bytes();
    let before = funding_state(ledger, key, seen).await?;
    let (status, body, envelope) =
        original_score_fund(ledger, base, admin.clone(), nonce, amount).await?;
    if status == StatusCode::OK {
        seen.push((envelope, json!({ "Funded": { "account": hex::encode(key), "nonce": nonce, "amount": amount.to_string() } })));
    }
    let after = funding_state(ledger, key, seen).await?;
    Ok(json!({
        "account": hex::encode(key), "nonce": nonce, "amount": amount.to_string(),
        "status": status.as_u16(), "body": std::str::from_utf8(&body)?, "before": before, "after": after,
    }))
}

async fn score_ledger(admin: &SigningKey) -> Result<Ledger> {
    let mut config = wasmtime::Config::default();
    starstream_ledger::server::configure_wasmtime(&mut config);
    let engine = wasmtime::Engine::new(&config).map_err(|error| anyhow::anyhow!("{error:#}"))?;
    Ledger::new(
        engine,
        128,
        u64::MAX,
        NETWORK,
        admin.verifying_key(),
        stream::empty(),
        CardanoCtx::default(),
    )
    .await
}

async fn saturation_observation() -> Result<Value> {
    let admin = SigningKey::from_bytes(&[0x42; 32]);
    let ledger = score_ledger(&admin).await?;
    let base = Uri::from_static("/");
    let mut seen = Vec::new();
    let initial = capture_funding(&ledger, &base, &admin, 1, u64::MAX - 5, &mut seen).await?;
    let limit = capture_funding(&ledger, &base, &admin, 2, 10, &mut seen).await?;
    ensure!(initial["status"] == 200 && limit["status"] == 200);
    ensure!(limit["after"]["account"]["balance"] == u64::MAX.to_string());
    Ok(limit)
}

async fn original_score_publication(wasm: &[u8]) -> Result<Value> {
    let admin = SigningKey::from_bytes(&[0x42; 32]);
    let ledger = score_ledger(&admin).await?;
    let account_key = admin.verifying_key().to_bytes();
    let mut seen = Vec::new();
    let initial = funding_state(&ledger, account_key, &seen).await?;
    let base = Uri::from_static("/");
    let original_publish = build_publish_envelope(
        admin.clone(),
        NETWORK,
        Publish {
            nonce: 1,
            wasm: wasm.into(),
        },
    )?;
    let fee = u64::try_from(original_publish.len())?;
    let (unfunded, unfunded_envelope) =
        submit_publish(&ledger, &base, admin.clone(), wasm, 1).await?;
    ensure!(
        unfunded.status() == StatusCode::PAYMENT_REQUIRED
            && unfunded_envelope.as_ref() == original_publish
    );
    let missing = unfunded.into_body().collect().await?.to_bytes();
    ensure!(
        std::str::from_utf8(&missing)?
            == format!(
                "account ID `{}` not found",
                hex::encode(admin.verifying_key().to_bytes()),
            )
    );

    let after_unfunded = funding_state(&ledger, account_key, &seen).await?;
    ensure!(initial == after_unfunded && initial["account"].is_null());
    let digest: [u8; 32] = Sha256::digest(wasm).into();
    let lookup = build_contract_get_request(&base, &digest, Some(APPLICATION_WASM))?;
    let unfunded_lookup_status = ledger.handle_http(lookup).await?.status();
    ensure!(unfunded_lookup_status == StatusCode::NOT_FOUND);
    let balance = fee.saturating_sub(1000);
    let first_funding = capture_funding(&ledger, &base, &admin, 1, balance, &mut seen).await?;
    ensure!(first_funding["status"] == 200);
    let repeat_funding = capture_funding(&ledger, &base, &admin, 1, balance, &mut seen).await?;
    ensure!(
        repeat_funding["status"] == 409
            && repeat_funding["body"] == "nonce must be higher than 1, got 1"
            && repeat_funding["before"] == repeat_funding["after"]
    );

    let underfunded =
        score_publish_attempt_with_blocks(&ledger, &base, admin.clone(), wasm, 1, Some(&mut seen))
            .await?;
    ensure!(underfunded["status"] == 402 && underfunded["fee"] == fee);
    let retry =
        score_publish_attempt_with_blocks(&ledger, &base, admin.clone(), wasm, 1, Some(&mut seen))
            .await?;
    ensure!(retry["status"] == 409 && retry["before"] == underfunded["after"]);
    let topup = capture_funding(&ledger, &base, &admin, 2, fee - balance, &mut seen).await?;
    ensure!(topup["status"] == 200);
    let installed =
        score_publish_attempt_with_blocks(&ledger, &base, admin.clone(), wasm, 2, Some(&mut seen))
            .await?;
    ensure!(
        installed["status"] == 201
            && installed["after"] == json!({"balance":0,"nonce":2,"height":3})
    );
    let after_publication = funding_state(&ledger, account_key, &seen).await?;
    // This additional output makes the stored public interface observable through its ordinary read path.
    let binary = Sha256::digest(wasm).into();
    let rpc = read_rpc_for_new_output(
        &ledger,
        &base,
        admin,
        RpcLookup {
            instance: "score-progress",
            contract: binary,
            index: 0,
            nonce: 3,
            spend: false,
        },
    )
    .await?;
    ensure!(rpc["status"] == 200);
    Ok(json!({
        "publication": [underfunded, retry, installed], "rpc":rpc,
        "funding": [first_funding, repeat_funding, topup],
        "initial_account": initial, "after_unfunded": after_unfunded, "unfunded_lookup_status": unfunded_lookup_status.as_u16(),
        "after_publication": after_publication,
    }))
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let mode = std::env::args()
        .nth(1)
        .context("expected a publication observation mode")?;
    let mut input = Vec::new();
    std::io::stdin().read_to_end(&mut input)?;
    if mode == "--score-http-outputs" {
        println!("{}", score_outputs::observe(&input).await?);
        return Ok(());
    }
    if mode == "--spinner-rpc" {
        println!("{}", spinner_rpc::observe(&input).await?);
        return Ok(());
    }
    if mode == "--score-http-publication" {
        println!("{}", original_score_publication(&input).await?);
        return Ok(());
    }
    if mode == "--funding-authority" {
        println!("{}", funding_authority::observe().await?);
        return Ok(());
    }
    if mode == "--funding-saturation" {
        println!("{}", saturation_observation().await?);
        return Ok(());
    }
    let mut rpc_output_index = 0;
    let mut rpc_contract = None;
    let mut spend_rpc_output = false;
    let (wasm, balance, nonce, prepublish_nonce, rpc_instance) = match mode.as_str() {
        "--wat" => (wat::parse_bytes(&input)?.to_vec(), 1 << 20, 2, None, None),
        "--component" => (input, 1 << 20, 2, None, None),
        "--publication-case" => {
            let request: Value = serde_json::from_slice(&input)?;
            let wasm = hex::decode(request["component"].as_str().context("missing component")?)?;
            let balance = request["balance"].as_u64().context("missing balance")?;
            let nonce = request["nonce"].as_u64().context("missing nonce")?;
            let rpc_instance = request["rpc_instance"].as_str().map(str::to_owned);
            spend_rpc_output = request["spend_rpc_output"].as_bool().unwrap_or(false);
            if let Some(index) = request["rpc_output_index"].as_u64() {
                rpc_output_index = index.try_into()?;
            }
            if let Some(contract) = request["rpc_output_contract"].as_str() {
                rpc_contract = Some(
                    hex::decode(contract)?
                        .try_into()
                        .map_err(|_| anyhow::anyhow!("expected 32-byte contract digest"))?,
                );
            }
            (
                wasm,
                balance,
                nonce,
                request["prepublish_nonce"].as_u64(),
                rpc_instance,
            )
        }
        _ => anyhow::bail!("unknown input mode"),
    };
    let exports = exports(&wasm)?;
    let digest: [u8; 32] = Sha256::digest(&wasm).into();
    let mut config = wasmtime::Config::default();
    starstream_ledger::server::configure_wasmtime(&mut config);
    let engine = wasmtime::Engine::new(&config).map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let admin = SigningKey::from_bytes(&[0x42; 32]);
    let account = admin.verifying_key().to_bytes();
    let ledger = Ledger::new(
        engine,
        128,
        1_000_000,
        NETWORK,
        admin.verifying_key(),
        stream::empty(),
        CardanoCtx::default(),
    )
    .await?;
    let base = Uri::from_static("/");
    let mut seen = Vec::new();
    let funded = capture_funding(&ledger, &base, &admin, 1, balance, &mut seen).await?;
    ensure!(funded["status"] == 200, "fund setup failed");
    if let Some(nonce) = prepublish_nonce {
        let (initial, envelope) =
            submit_publish(&ledger, &base, admin.clone(), &wasm, nonce).await?;
        ensure!(
            initial.status() == StatusCode::CREATED,
            "duplicate-control setup failed"
        );
        seen.push((
            envelope,
            json!({"Published": {"digest": hex::encode(digest)}}),
        ));
    }
    let before = ledger_state(&ledger, account).await?;
    let before_blocks = recorded_actions(
        &ledger,
        before["height"].as_u64().context("invalid ledger height")?,
        &seen,
    )
    .await?;
    let (response, envelope) = submit_publish(&ledger, &base, admin.clone(), &wasm, nonce).await?;
    let status = response.status().as_u16();
    let location = response
        .headers()
        .get(LOCATION)
        .map(|value| value.to_str().map(ToOwned::to_owned))
        .transpose()?;
    let body = response.into_body().collect().await?.to_bytes();
    let after = ledger_state(&ledger, account).await?;
    if status == 201 {
        seen.push((
            envelope.clone(),
            json!({"Published": {"digest": hex::encode(digest)}}),
        ));
    }
    let after_blocks = recorded_actions(
        &ledger,
        after["height"].as_u64().context("invalid ledger height")?,
        &seen,
    )
    .await?;
    if status == 201 {
        let height = after["height"].as_u64().context("invalid ledger height")?;
        let last = height
            .checked_sub(1)
            .context("publication added no block")?;
        let (block,): (Option<Vec<Bytes>>,) =
            rpc(&ledger, LEDGER_BLOCK_INSTANCE, "get-block", (last,)).await?;
        ensure!(
            block.as_deref() == Some(std::slice::from_ref(&envelope)),
            "publication did not append the submitted envelope"
        );
    }
    let get = build_contract_get_request(&base, &digest, Some(APPLICATION_WASM))?;
    let response = ledger.handle_http(get).await?;
    let lookup_status = response.status().as_u16();
    let retrieved = response.into_body().collect().await?.to_bytes();
    let stored_component = if lookup_status == 200 {
        ensure!(
            retrieved == Bytes::from(wasm.clone()),
            "stored bytes differ from the publication input"
        );
        Some(hex::encode(retrieved))
    } else {
        None
    };
    let rpc = match rpc_instance {
        Some(instance) => {
            ensure!(
                status == 201,
                "only an accepted publication can expose a new output interface"
            );
            Some(
                read_rpc_for_new_output(
                    &ledger,
                    &base,
                    admin,
                    RpcLookup {
                        instance: &instance,
                        contract: rpc_contract.unwrap_or(digest),
                        index: rpc_output_index,
                        spend: spend_rpc_output,
                        nonce: nonce
                            .checked_add(1)
                            .context("output transaction nonce overflow")?,
                    },
                )
                .await?,
            )
        }
        None => None,
    };
    println!(
        "{}",
        json!({
            "status": status, "body": std::str::from_utf8(&body)?, "location": location,
            "digest": hex::encode(digest), "encoded_digest": encode_digest(&digest), "component": hex::encode(wasm),
            "exports": exports, "envelope_bytes": envelope.len(), "before": before, "after": after, "before_blocks": before_blocks, "after_blocks": after_blocks,
            "lookup_status": lookup_status, "stored_component": stored_component, "rpc": rpc
        })
    );
    Ok(())
}
