//! Shared helpers for driving `starstream_ledger::server::Ledger` in-process.

use core::task::{Context, Poll};
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::sync::{Arc, LazyLock};

use anyhow::{Context as _, anyhow, bail};
use bytes::Bytes;
use coset::{
    CoseSign1Builder, CoseSignBuilder, CoseSignatureBuilder, TaggedCborSerializable as _, iana,
};
use ed25519_dalek::{Signer as _, SigningKey, VerifyingKey};
use futures::future::BoxFuture;
use http::header::{ACCEPT, CONTENT_TYPE};
use http::{Method, Request, StatusCode, Uri};
use http_body_util::{BodyExt as _, Full};
use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};
use starstream_ledger::runtime::{DataState, GlobalValue, ModuleState};
use starstream_ledger::server::{DEFAULT_FUEL, DEFAULT_MAX_REQUESTS, Ledger, configure_wasmtime};
use starstream_ledger::{
    APPLICATION_COSE, CardanoCtx, CoroutineId, Envelope, Fund, Message, Publish, Transaction,
    TransactionEvent, TransactionInput, TransactionOutput, coroutine_seed,
};
use wrpc::http::{OutgoingParams, Service};

pub const TEST_NETWORK: &str = "starstream:test";

/// Match the native HTTP envelope budget when materializing synthetic state.
/// A sparse fixture beyond this limit is outside the observer's setup domain.
pub const SETUP_BYTES: usize = 1 << 24;
pub const SETUP_SLOTS: usize = SETUP_BYTES / size_of::<TransactionOutput>();

/// Shared configured Wasmtime engine reused across all in-process `Ledger` instances.
pub fn shared_engine() -> wasmtime::Engine {
    static ENGINE: LazyLock<wasmtime::Engine> = LazyLock::new(|| {
        let mut config = wasmtime::Config::new();
        configure_wasmtime(&mut config);
        wasmtime::Engine::new(&config).expect("failed to build wasmtime engine")
    });
    ENGINE.clone()
}

/// Build a fresh in-process [`Ledger`].
pub fn new_ledger(admin: VerifyingKey, genesis: Vec<TransactionOutput>) -> Arc<Ledger> {
    Arc::new(Ledger::new(
        shared_engine(),
        u32::from(DEFAULT_MAX_REQUESTS),
        DEFAULT_FUEL,
        true,
        TEST_NETWORK,
        admin,
        genesis,
        CardanoCtx::default(),
    ))
}

/// Deterministic [`CoroutineId`] for genesis output `index`.
pub fn genesis_coroutine_id(index: usize) -> CoroutineId {
    CoroutineId {
        seed: coroutine_seed(&BTreeMap::new()),
        index: u32::try_from(index).expect("genesis index exceeds u32"),
    }
}

/// Populate `coroutine` on every output of `tx` so new outputs carry the
/// transaction's `coroutine_seed(&tx.nonces)` with distinct creation indices
/// and continued outputs inherit the `CoroutineId` of the input they continue.
pub fn assign_transaction_coroutines(
    tx: &mut Transaction,
    output_coroutines: &BTreeMap<TransactionInput, CoroutineId>,
) {
    let seed = coroutine_seed(&tx.nonces);
    let mut next_new_index: u32 = 0;
    for out in &mut tx.outputs {
        if let Some(in_idx) = out.input {
            if let Some(inp) = usize::try_from(in_idx).ok().and_then(|i| tx.inputs.get(i))
                && let Some(&coro) = output_coroutines.get(inp)
            {
                out.coroutine = coro;
            }
        } else {
            out.coroutine = CoroutineId {
                seed,
                index: next_new_index,
            };
            next_new_index += 1;
        }
    }
}

/// In-process wRPC [`Service`] forwarding directly to [`Ledger::handle_http`].
#[derive(Clone)]
pub struct InProcessService(pub Arc<Ledger>);

impl Service<Request<OutgoingParams>> for InProcessService {
    type Response = http::Response<Full<Bytes>>;
    type Error = anyhow::Error;
    type Future = BoxFuture<'static, Result<Self::Response, Self::Error>>;

    fn poll_ready(&mut self, _: &mut Context<'_>) -> Poll<Result<(), Self::Error>> {
        Poll::Ready(Ok(()))
    }

    fn call(&mut self, req: Request<OutgoingParams>) -> Self::Future {
        let ledger = Arc::clone(&self.0);
        Box::pin(async move {
            let (parts, body) = req.into_parts();
            let body = body
                .collect()
                .await
                .context("failed to collect outgoing wRPC params")?;
            let req = Request::from_parts(parts, Full::new(body.to_bytes()));
            let res = ledger
                .handle_http(req)
                .await
                .context("in-process handle_http failed")?;
            let (parts, body) = res.into_parts();
            let body = body
                .collect()
                .await
                .context("failed to collect in-process response body")?
                .to_bytes();
            if !parts.status.is_success() {
                bail!(
                    "wRPC HTTP status {}: {}",
                    parts.status,
                    String::from_utf8_lossy(&body)
                );
            }
            Ok(http::Response::from_parts(parts, Full::new(body)))
        })
    }
}

pub fn wrpc_client(ledger: &Arc<Ledger>) -> wrpc::http::Client<InProcessService> {
    wrpc::http::Client::new(
        Uri::from_static("http://localhost/rpc"),
        InProcessService(Arc::clone(ledger)),
    )
}

/// Send an HTTP request directly to `Ledger::handle_http` and collect `(status, body)`.
pub async fn send_http(
    ledger: &Ledger,
    req: Request<Full<Bytes>>,
) -> anyhow::Result<(StatusCode, Bytes)> {
    let res = ledger
        .handle_http(req)
        .await
        .context("handle_http returned HTTP error")?;
    let status = res.status();
    let body = res
        .into_body()
        .collect()
        .await
        .context("failed to collect response body")?
        .to_bytes();
    Ok((status, body))
}

/// POST a raw COSE envelope to `/rpc`.
pub async fn post_cose(ledger: &Ledger, envelope: Vec<u8>) -> anyhow::Result<(StatusCode, String)> {
    let req = Request::builder()
        .method(Method::POST)
        .uri("http://localhost/rpc")
        .header(CONTENT_TYPE, APPLICATION_COSE.to_string())
        .body(Full::new(Bytes::from(envelope)))?;
    let (status, body) = send_http(ledger, req).await?;
    Ok((status, String::from_utf8_lossy(&body).into_owned()))
}

/// GET an arbitrary path on the in-process ledger with optional `Accept` header.
pub async fn get_path(
    ledger: &Ledger,
    path_and_query: &str,
    accept: Option<&str>,
) -> anyhow::Result<(StatusCode, Bytes)> {
    let mut builder = Request::builder()
        .method(Method::GET)
        .uri(format!("http://localhost{path_and_query}"));
    if let Some(accept) = accept {
        builder = builder.header(ACCEPT, accept);
    }
    let req = builder.body(Full::default())?;
    send_http(ledger, req).await
}

/// Build a canonical `COSE_Sign1` envelope signed by `key`.
pub fn build_sign1_envelope(key: &SigningKey, payload: Vec<u8>) -> anyhow::Result<Vec<u8>> {
    let protected = coset::HeaderBuilder::new()
        .algorithm(iana::Algorithm::EdDSA)
        .key_id(key.verifying_key().to_bytes().into())
        .build();
    CoseSign1Builder::new()
        .protected(protected)
        .payload(payload)
        .create_signature(b"", |data| key.sign(data).to_bytes().into())
        .build()
        .to_tagged_vec()
        .context("failed to serialize COSE_Sign1 envelope")
}

/// Build a canonical `COSE_Sign` envelope signed by `keys` (may be 0, 1, or N keys).
pub fn build_sign_envelope(keys: &[SigningKey], payload: Vec<u8>) -> anyhow::Result<Vec<u8>> {
    let mut builder = CoseSignBuilder::new().payload(payload);
    for key in keys {
        let protected = coset::HeaderBuilder::new()
            .algorithm(iana::Algorithm::EdDSA)
            .key_id(key.verifying_key().to_bytes().into())
            .build();
        let sig = CoseSignatureBuilder::new().protected(protected).build();
        builder = builder.add_created_signature(sig, b"", |data| key.sign(data).to_bytes().into());
    }
    builder
        .build()
        .to_tagged_vec()
        .context("failed to serialize COSE_Sign envelope")
}

/// CBOR integers beyond the native major types use bignum tags 2 and 3.
pub fn integer_field(value: i128) -> anyhow::Result<Vec<u8>> {
    let mut enc = minicbor::Encoder::new(Vec::new());
    if let Ok(n) = minicbor::data::Int::try_from(value) {
        enc.int(n)?;
    } else {
        let magnitude = if value < 0 { !value } else { value };
        let bytes = magnitude.to_be_bytes();
        enc.tag(minicbor::data::Tag::new(if value < 0 { 3 } else { 2 }))?
            .bytes(&bytes[(magnitude.leading_zeros() / 8) as usize..])?;
    }
    Ok(enc.into_writer())
}

/// Start with a valid native envelope and replace exactly one CBOR field.
/// This keeps framing errors and signature failures out of field-width tests.
pub async fn check_invalid_field(
    ledger: &Ledger,
    keys: &[SigningKey],
    message: Message,
    field: usize,
    replacement: Vec<u8>,
) -> anyhow::Result<()> {
    use starstream_ledger::cose::{EnvelopeReadError, read_envelope};
    let sign = |payload| match keys {
        [single] => build_sign1_envelope(single, payload),
        _ => build_sign_envelope(keys, payload),
    };
    let control = Envelope {
        network: TEST_NETWORK.into(),
        message,
    };
    let mut payload = minicbor::to_vec(&control)?;
    anyhow::ensure!(
        read_envelope(&sign(payload.clone())?)?.1 == control,
        "invalid control envelope"
    );
    let mut decoder = minicbor::Decoder::new(&payload);
    anyhow::ensure!(decoder.array()? == Some(3));
    decoder.str()?;
    decoder.u8()?;
    anyhow::ensure!(decoder.array()?.is_some_and(|n| n > field as u64));
    for _ in 0..field {
        decoder.skip()?;
    }
    let start = decoder.position();
    decoder.skip()?;
    payload.splice(start..decoder.position(), replacement);
    let env = sign(payload)?;
    let Err(err @ EnvelopeReadError::Decoding(_)) = read_envelope(&env) else {
        bail!("invalid field {field} did not cause an envelope decode error");
    };
    let (status, body) = post_cose(ledger, env).await?;
    anyhow::ensure!(
        status == StatusCode::BAD_REQUEST && body == err.to_string(),
        "expected native field rejection {err}, got {status}: {body}"
    );
    Ok(())
}

pub fn encode_fund_envelope(signers: &[SigningKey], fund: Fund) -> anyhow::Result<Vec<u8>> {
    let payload = minicbor::to_vec(Envelope {
        network: TEST_NETWORK.into(),
        message: Message::Fund(fund),
    })?;
    if let [single] = signers {
        build_sign1_envelope(single, payload)
    } else {
        build_sign_envelope(signers, payload)
    }
}

pub fn encode_publish_envelope(key: &SigningKey, publish: Publish) -> anyhow::Result<Vec<u8>> {
    let payload = minicbor::to_vec(Envelope {
        network: TEST_NETWORK.into(),
        message: Message::Publish(publish),
    })?;
    build_sign1_envelope(key, payload)
}

pub fn encode_transaction_envelope(
    signers: &[SigningKey],
    tx: Transaction,
) -> anyhow::Result<Vec<u8>> {
    let payload = minicbor::to_vec(Envelope {
        network: TEST_NETWORK.into(),
        message: Message::Transaction(tx),
    })?;
    build_sign_envelope(signers, payload)
}

/// Bijection between case public-key bytes and live Ed25519 [`SigningKey`]s.
///
/// Known test keys (like `[0x42; 32]`) map to themselves identically. Any other
/// 32-byte key receives a deterministic valid Ed25519 keypair so signatures can
/// be produced and verified by `Ledger::handle_http`, and mapped back when
/// projecting state back to KRS terms.
#[derive(Default)]
pub struct KeyBook {
    known_seeds: HashMap<[u8; 32], SigningKey>,
    forward: HashMap<[u8; 32], SigningKey>,
    reverse: HashMap<[u8; 32], [u8; 32]>,
}

impl KeyBook {
    pub fn new() -> Self {
        let mut book = Self::default();
        // Register common single-byte-repeated test seeds so known public keys map to themselves.
        for byte in 0u8..=255 {
            let sk = SigningKey::from_bytes(&[byte; 32]);
            let pk = sk.verifying_key().to_bytes();
            book.known_seeds.insert(pk, sk);
        }
        book
    }

    pub fn signing_key(&mut self, case_key: [u8; 32]) -> SigningKey {
        if let Some(sk) = self.forward.get(&case_key) {
            return sk.clone();
        }
        let sk = if let Some(known) = self.known_seeds.get(&case_key) {
            known.clone()
        } else {
            let mut h = Sha256::new();
            h.update(b"starstream-ledger-oracle-key:");
            h.update(case_key);
            let seed: [u8; 32] = h.finalize().into();
            SigningKey::from_bytes(&seed)
        };
        let real_pk = sk.verifying_key().to_bytes();
        self.forward.insert(case_key, sk.clone());
        self.reverse.insert(real_pk, case_key);
        sk
    }

    pub fn verifying_key(&mut self, case_key: [u8; 32]) -> VerifyingKey {
        self.signing_key(case_key).verifying_key()
    }

    pub fn unmap(&self, real_pk: &[u8; 32]) -> [u8; 32] {
        self.reverse.get(real_pk).copied().unwrap_or(*real_pk)
    }
}

// ---------------------------------------------------------------------------
// KRS JSON decoding/encoding helpers
// ---------------------------------------------------------------------------

pub fn parse_hex(v: &Value) -> anyhow::Result<Vec<u8>> {
    let s = v["$hex"]
        .as_str()
        .ok_or_else(|| anyhow!("expected {{\"$hex\": ...}}, got {v}"))?;
    hex::decode(s).context("invalid hex string")
}

pub fn parse_bytes32(v: &Value) -> anyhow::Result<[u8; 32]> {
    let bytes = parse_hex(v)?;
    <[u8; 32]>::try_from(bytes.as_slice())
        .map_err(|_| anyhow!("expected 32 bytes, got {}", bytes.len()))
}

pub fn hex_json(bytes: &[u8]) -> Value {
    json!({"$hex": hex::encode(bytes)})
}

/// Parse an arbitrary-precision integer encoded as JSON number, `{"$int": "..."}`, or numeric string.
pub fn parse_i128(v: &Value) -> anyhow::Result<i128> {
    if let Some(n) = v.as_i64() {
        return Ok(i128::from(n));
    }
    if let Some(n) = v.as_u64() {
        return Ok(i128::from(n));
    }
    if let Some(s) = v.get("$int").and_then(Value::as_str) {
        return s.parse::<i128>().context("invalid $int string");
    }
    if let Some(s) = v.as_str() {
        return s.parse::<i128>().context("invalid numeric string");
    }
    bail!("expected integer value, got {v}")
}

/// Encode a `u64` in KRS JSON format (JSON number if <= i64::MAX, else string/number).
pub fn u64_json(n: u64) -> Value {
    if n <= i64::MAX as u64 {
        json!(n)
    } else {
        json!(n.to_string())
    }
}

pub fn parse_map_entries(v: &Value) -> anyhow::Result<&[Value]> {
    if let Some(arr) = v.get("$map").and_then(Value::as_array) {
        Ok(arr.as_slice())
    } else if let Some(arr) = v.as_array() {
        Ok(arr.as_slice())
    } else if v.is_null() || v.as_object().is_some_and(|m| m.is_empty()) {
        Ok(&[])
    } else {
        bail!("expected map entries, got {v}")
    }
}

pub fn parse_set_entries(v: &Value) -> anyhow::Result<&[Value]> {
    if let Some(arr) = v.get("$set").and_then(Value::as_array) {
        Ok(arr.as_slice())
    } else if let Some(arr) = v.as_array() {
        Ok(arr.as_slice())
    } else if v.is_null() {
        Ok(&[])
    } else {
        bail!("expected set entries, got {v}")
    }
}

pub fn parse_list_entries(v: &Value) -> anyhow::Result<&[Value]> {
    if let Some(arr) = v.get("$list").and_then(Value::as_array) {
        Ok(arr.as_slice())
    } else if let Some(arr) = v.as_array() {
        Ok(arr.as_slice())
    } else if v.is_null() {
        Ok(&[])
    } else {
        bail!("expected list entries, got {v}")
    }
}

/// Unwrap either `{"Variant": body}` or `{"path::Variant": body}`.
pub fn unwrap_variant<'a>(v: &'a Value, short_name: &str) -> Option<&'a Value> {
    let obj = v.as_object()?;
    if let Some(body) = obj.get(short_name) {
        return Some(body);
    }
    let suffix = format!("::{short_name}");
    for (k, val) in obj {
        if k.ends_with(&suffix) {
            return Some(val);
        }
    }
    None
}

pub fn parse_output_ref(v: &Value) -> anyhow::Result<TransactionInput> {
    if let Some(g) = unwrap_variant(v, "Genesis") {
        let idx = parse_i128(&g["index"])?;
        let index = u32::try_from(idx).map_err(|_| anyhow!("invalid-output-index"))?;
        Ok(TransactionInput::genesis(index))
    } else if let Some(t) = unwrap_variant(v, "Transaction") {
        let digest =
            parse_bytes32(&t["digest"]).map_err(|_| anyhow!("invalid-transaction-digest"))?;
        let idx = parse_i128(&t["index"])?;
        let index = u32::try_from(idx).map_err(|_| anyhow!("invalid-output-index"))?;
        Ok(TransactionInput::new(digest, index))
    } else {
        bail!("unexpected OutputRef: {v}")
    }
}

pub fn output_ref_json(input: &TransactionInput) -> Value {
    match input.transaction {
        None => json!({"Genesis": {"index": input.index}}),
        Some(digest) => json!({"Transaction": {"digest": hex_json(&digest), "index": input.index}}),
    }
}

pub fn parse_snapshot(v: &Value) -> anyhow::Result<TransactionOutput> {
    let s = unwrap_variant(v, "Snapshot").ok_or_else(|| anyhow!("expected Snapshot, got {v}"))?;
    let contract = parse_bytes32(&s["contract"]).map_err(|_| anyhow!("invalid-contract-digest"))?;
    let instance = s["instance"]
        .as_str()
        .ok_or_else(|| anyhow!("expected instance string"))?
        .into();
    let mut methods = BTreeSet::new();
    for m in parse_set_entries(&s["methods"])? {
        let h = unwrap_variant(m, "Hash").ok_or_else(|| anyhow!("expected MethodHash"))?;
        let first = u64::try_from(parse_i128(&h["first"])?)?;
        let second = u64::try_from(parse_i128(&h["second"])?)?;
        let third = u64::try_from(parse_i128(&h["third"])?)?;
        let fourth = u64::try_from(parse_i128(&h["fourth"])?)?;
        methods.insert((first, second, third, fourth));
    }
    let storage = parse_hex(&s["storage"])?.into_boxed_slice();
    let mut state = Vec::new();
    for m in parse_list_entries(&s["modules"])? {
        let ms = unwrap_variant(m, "Snapshot").ok_or_else(|| anyhow!("expected ModuleSnapshot"))?;
        let mut memories = Vec::new();
        for mem in parse_list_entries(&ms["memories"])? {
            memories.push(u64::try_from(parse_i128(mem)?)?);
        }
        let mut globals = Vec::new();
        for g in parse_list_entries(&ms["globals"])? {
            if let Some(x) = unwrap_variant(g, "I32") {
                globals.push(GlobalValue::I32(i32::try_from(parse_i128(&x["value"])?)?));
            } else if let Some(x) = unwrap_variant(g, "I64") {
                globals.push(GlobalValue::I64(i64::try_from(parse_i128(&x["value"])?)?));
            } else if let Some(x) = unwrap_variant(g, "F32") {
                globals.push(GlobalValue::F32(u32::try_from(parse_i128(&x["bits"])?)?));
            } else if let Some(x) = unwrap_variant(g, "F64") {
                globals.push(GlobalValue::F64(u64::try_from(parse_i128(&x["bits"])?)?));
            } else if let Some(x) = unwrap_variant(g, "V128") {
                let raw = parse_hex(&x["bits"])?;
                let arr: [u8; 16] = raw
                    .as_slice()
                    .try_into()
                    .map_err(|_| anyhow!("v128 must be 16 bytes"))?;
                globals.push(GlobalValue::V128(arr));
            } else {
                bail!("unexpected GlobalValue: {g}");
            }
        }
        let mut data = Vec::new();
        for d in parse_list_entries(&ms["data"])? {
            let seg = unwrap_variant(d, "Segment").ok_or_else(|| anyhow!("expected MemoryData"))?;
            data.push(DataState {
                memory_index: u32::try_from(parse_i128(&seg["memory"])?)?,
                offset: u32::try_from(parse_i128(&seg["offset"])?)?,
                data: parse_hex(&seg["bytes"])?,
            });
        }
        state.push(ModuleState {
            memories,
            globals,
            data,
        });
    }
    let input = if s["input"].as_str() == Some("New")
        || s["input"]
            .as_str()
            .is_some_and(|name| name.ends_with("::New"))
    {
        None
    } else if let Some(c) = unwrap_variant(&s["input"], "Continued") {
        let idx = parse_i128(&c["index"])?;
        Some(u32::try_from(idx).map_err(|_| anyhow!("invalid-previous-input-index"))?)
    } else {
        bail!("unexpected PreviousInput: {}", s["input"]);
    };
    Ok(TransactionOutput {
        contract,
        instance,
        methods,
        storage,
        state,
        input,
        coroutine: CoroutineId::default(),
    })
}

pub fn snapshot_json(out: &TransactionOutput) -> Value {
    let methods: Vec<Value> = out
        .methods
        .iter()
        .map(|(a, b, c, d)| {
            json!({"Hash": {
                "first": u64_json(*a),
                "second": u64_json(*b),
                "third": u64_json(*c),
                "fourth": u64_json(*d),
            }})
        })
        .collect();
    let modules: Vec<Value> = out
        .state
        .iter()
        .map(|ms| {
            let memories: Vec<Value> = ms.memories.iter().map(|m| u64_json(*m)).collect();
            let globals: Vec<Value> = ms
                .globals
                .iter()
                .map(|g| match g {
                    GlobalValue::I32(v) => json!({"I32": {"value": v}}),
                    GlobalValue::I64(v) => json!({"I64": {"value": v}}),
                    GlobalValue::F32(b) => json!({"F32": {"bits": b}}),
                    GlobalValue::F64(b) => json!({"F64": {"bits": u64_json(*b)}}),
                    GlobalValue::V128(b) => json!({"V128": {"bits": hex_json(b)}}),
                })
                .collect();
            let data: Vec<Value> = ms
                .data
                .iter()
                .map(|d| {
                    json!({"Segment": {
                        "memory": d.memory_index,
                        "offset": d.offset,
                        "bytes": hex_json(&d.data),
                    }})
                })
                .collect();
            json!({"Snapshot": {"memories": memories, "globals": globals, "data": data}})
        })
        .collect();
    let input = match out.input {
        None => json!("New"),
        Some(idx) => json!({"Continued": {"index": idx}}),
    };
    json!({"Snapshot": {
        "contract": hex_json(&out.contract),
        "instance": &*out.instance,
        "methods": methods,
        "storage": hex_json(&out.storage),
        "modules": modules,
        "input": input,
    }})
}

pub fn parse_event(v: &Value) -> anyhow::Result<TransactionEvent> {
    let e = unwrap_variant(v, "Event").ok_or_else(|| anyhow!("expected Event, got {v}"))?;
    Ok(TransactionEvent {
        abi_name: e["abi"]
            .as_str()
            .ok_or_else(|| anyhow!("expected event abi"))?
            .into(),
        name: e["name"]
            .as_str()
            .ok_or_else(|| anyhow!("expected event name"))?
            .into(),
        params: parse_hex(&e["payload"])?.into_boxed_slice(),
    })
}

pub fn event_json(ev: &TransactionEvent) -> Value {
    json!({"Event": {
        "abi": &*ev.abi_name,
        "name": &*ev.name,
        "payload": hex_json(&ev.params),
    }})
}

/// A published map is unordered. Each setup transaction must follow both
/// its parents and every lower nonce of each of its signers.
pub fn order_history(
    history: &mut Vec<([u8; 32], Transaction)>,
) -> anyhow::Result<BTreeSet<TransactionInput>> {
    let mut pending = BTreeMap::new();
    let mut spent = BTreeSet::new();
    for (digest, tx) in history.drain(..) {
        for input in &tx.inputs {
            anyhow::ensure!(spent.insert(input.clone()), "history spends an input twice");
        }
        anyhow::ensure!(
            pending.insert(digest, tx).is_none(),
            "duplicate published digest"
        );
    }
    while !pending.is_empty() {
        let ready = pending.iter().find(|(_, tx)| {
            tx.inputs
                .iter()
                .all(|input| input.transaction.is_none_or(|d| !pending.contains_key(&d)))
                && tx.nonces.iter().all(|(key, nonce)| {
                    !pending
                        .values()
                        .any(|other| other.nonces.get(key).is_some_and(|n| n < nonce))
                })
        });
        let (&digest, _) = ready.context("conflicting history dependencies or signer nonces")?;
        history.push((
            digest,
            pending
                .remove(&digest)
                .expect("selected pending transaction"),
        ));
    }
    Ok(spent)
}

pub fn transaction_json(
    tx: &Transaction,
    keybook: &KeyBook,
    aliases: &HashMap<[u8; 32], [u8; 32]>,
) -> Value {
    let inputs: Vec<Value> = tx
        .inputs
        .iter()
        .cloned()
        .map(|mut input| {
            if let Some(real) = input.transaction
                && let Some((case, _)) = aliases.iter().find(|(_, d)| **d == real)
            {
                input.transaction = Some(*case);
            }
            output_ref_json(&input)
        })
        .collect();
    let outputs: Vec<Value> = tx.outputs.iter().map(snapshot_json).collect();
    let events: Vec<Value> = tx.events.iter().map(event_json).collect();
    let nonces: Vec<Value> = tx
        .nonces
        .iter()
        .map(|(k, n)| json!([hex_json(&keybook.unmap(k)), u64_json(*n)]))
        .collect();
    let required_signers: Vec<Value> = tx.required_signers.iter().map(|s| u64_json(*s)).collect();
    json!({"Contents": {
        "inputs": inputs,
        "outputs": outputs,
        "events": events,
        "nonces": nonces,
        "required_signers": required_signers,
    }})
}

pub fn parse_published_transaction(
    v: &Value,
    keybook: &mut KeyBook,
) -> anyhow::Result<Transaction> {
    let c = unwrap_variant(v, "Contents").ok_or_else(|| anyhow!("expected Contents, got {v}"))?;
    let mut inputs = Vec::new();
    for item in parse_list_entries(&c["inputs"])? {
        inputs.push(parse_output_ref(item)?);
    }
    let mut outputs = Vec::new();
    for item in parse_list_entries(&c["outputs"])? {
        outputs.push(parse_snapshot(item)?);
    }
    let mut events = Vec::new();
    for item in parse_list_entries(&c["events"])? {
        events.push(parse_event(item)?);
    }
    let mut nonces = BTreeMap::new();
    for entry in parse_map_entries(&c["nonces"])? {
        let pair = entry
            .as_array()
            .ok_or_else(|| anyhow!("expected nonce [key, val]"))?;
        let key = parse_bytes32(&pair[0])?;
        let real_key = keybook.verifying_key(key).to_bytes();
        let nonce = u64::try_from(parse_i128(&pair[1])?)?;
        nonces.insert(real_key, nonce);
    }
    let mut required_signers = BTreeSet::new();
    for s in parse_set_entries(&c["required_signers"])? {
        required_signers.insert(u64::try_from(parse_i128(s)?)?);
    }
    Ok(Transaction {
        inputs,
        outputs,
        events,
        proof: Box::new([]),
        nonces,
        required_signers,
    })
}

/// Convert a decoded WIT package (`wit_parser::Resolve` + `PackageId`) produced
/// by `starstream_ledger::server::wit::utxo_wits` into KRS `RpcInstance` JSON.
pub fn wit_wasm_to_rpc_instance(instance_name: &str, wit_wasm: &[u8]) -> anyhow::Result<Value> {
    let decoded = wit_component::decode(wit_wasm).context("failed to decode UTXO WIT wasm")?;
    let wit_component::DecodedWasm::WitPackage(resolve, pkg_id) = decoded else {
        bail!("expected WitPackage from /rpc WIT response");
    };
    let pkg = &resolve.packages[pkg_id];
    let &iface_id = pkg
        .interfaces
        .get("utxo")
        .ok_or_else(|| anyhow!("decoded WIT package missing `utxo` interface"))?;
    let iface = &resolve.interfaces[iface_id];
    let mut methods = Vec::new();
    for (name, func) in &iface.functions {
        let params: Vec<Value> = func
            .params
            .iter()
            .map(|p| {
                Ok(json!({"Parameter": {
                    "name": p.name,
                    "ty": wit_type_to_json(&resolve, p.ty)?,
                }}))
            })
            .collect::<anyhow::Result<_>>()?;
        let result = match func.result {
            None => json!("Absent"),
            Some(ty) => json!({"Present": {"ty": wit_type_to_json(&resolve, ty)?}}),
        };
        methods.push(json!({"Freestanding": {
            "name": name,
            "parameters": params,
            "result": result,
        }}));
    }
    Ok(json!({"Instance": {
        "name": instance_name,
        "methods": methods,
    }}))
}

fn wit_type_to_json(resolve: &wit_parser::Resolve, ty: wit_parser::Type) -> anyhow::Result<Value> {
    use wit_parser::{Type, TypeDefKind};
    Ok(match ty {
        Type::Bool => json!("Boolean"),
        Type::U8 => json!({"Unsigned": {"width": 8}}),
        Type::U16 => json!({"Unsigned": {"width": 16}}),
        Type::U32 => json!({"Unsigned": {"width": 32}}),
        Type::U64 => json!({"Unsigned": {"width": 64}}),
        Type::S8 => json!({"Signed": {"width": 8}}),
        Type::S16 => json!({"Signed": {"width": 16}}),
        Type::S32 => json!({"Signed": {"width": 32}}),
        Type::S64 => json!({"Signed": {"width": 64}}),
        Type::F32 => json!({"Other": {"kind": "f32"}}),
        Type::F64 => json!({"Other": {"kind": "f64"}}),
        Type::Char => json!({"Other": {"kind": "char"}}),
        Type::String => json!({"Other": {"kind": "string"}}),
        Type::ErrorContext => json!({"Other": {"kind": "error-context"}}),
        Type::Id(id) => match &resolve.types[id].kind {
            TypeDefKind::Option(inner) => {
                json!({"Option": {"element": wit_type_to_json(resolve, *inner)?}})
            }
            TypeDefKind::Result(r) => {
                let ok = match r.ok {
                    None => json!("Absent"),
                    Some(t) => json!({"Present": {"ty": wit_type_to_json(resolve, t)?}}),
                };
                let err = match r.err {
                    None => json!("Absent"),
                    Some(t) => json!({"Present": {"ty": wit_type_to_json(resolve, t)?}}),
                };
                json!({"Result": {"ok": ok, "err": err}})
            }
            TypeDefKind::Tuple(t) => {
                let members: Vec<Value> = t
                    .types
                    .iter()
                    .map(|m| wit_type_to_json(resolve, *m))
                    .collect::<anyhow::Result<_>>()?;
                json!({"Tuple": {"members": members}})
            }
            TypeDefKind::Type(alias) => wit_type_to_json(resolve, *alias)?,
            other => bail!("unexpected WIT TypeDefKind in UTXO interface: {other:?}"),
        },
    })
}

pub fn final_answer(cells: Value) -> Value {
    json!({
        "end": "final",
        "cells": cells,
        "readings": [],
    })
}

pub fn rejected_answer(end: &str, reason: &str) -> Value {
    json!({
        "end": "rejected",
        "refused": {"end": end, "reason": reason},
        "readings": [],
    })
}

pub fn could_not_apply(reason: impl Into<String>) -> Value {
    json!({
        "end": "could-not-apply",
        "reason": reason.into(),
        "readings": [],
    })
}
