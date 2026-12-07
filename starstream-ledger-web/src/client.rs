//! Starstream ledger client, which executes coordination scripts locally and
//! signs envelopes, sending its requests to a ledger HTTP API through the
//! embedder.
//!
//! `client_start` sets the base URL of the ledger HTTP API and the fuel of a
//! coordination script call, which cannot be interrupted, including loading
//! its inputs and reading and snapshotting its outputs. Each operation runs
//! to completion, passes its outcome to the `client_result` import and returns
//! 0, or returns -1 after passing a message to the `client_error` import. The
//! requests of an operation go to the `client_fetch` import, which the
//! embedder answers by calling `client_fetch_response` or `client_fetch_error`.
//! An operation started while another is in progress, or after one trapped,
//! fails. Operations must be entered through `WebAssembly.promising`, see
//! [`starstream_runtime_web`]. The other exports do not suspend, so the
//! embedder may call them while an operation is suspended.

use core::cell::RefCell;
use core::iter::zip;
use core::sync::atomic::{AtomicBool, AtomicU64, Ordering};

use std::collections::{BTreeMap, HashMap};
use std::panic;
use std::rc::Rc;
use std::sync::{Once, OnceLock};

use anyhow::{Context as _, anyhow, bail, ensure};
use bytes::{Bytes, BytesMut};
use ed25519_dalek::{SigningKey, VerifyingKey};
use futures::channel::oneshot;
use futures::try_join;
use http_body_util::{BodyExt as _, Full};
use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};
use starstream_ledger::client::http::{Client, ClientBuilder, Transport, TransportService};
use starstream_ledger::client::runtime::{
    self, CompiledContract, Contract, Ctx, call_coordination_script, compile_contract,
    resolve_utxo_results,
};
use starstream_ledger::wrpc::bindings::starstream::ledger::types;
use starstream_ledger::{CardanoCtx, Transaction, TransactionInput};
use starstream_runtime::{CoordinationScriptExport, ScriptValueType};
use starstream_runtime_web::{block_on, configure_wasmtime, disable_cranelift_profiler};
use tokio_util::codec::{Decoder as _, Encoder as _};
use wasmtime::Store;
use wasmtime::component::types::ComponentExtern;
use wasmtime::component::{Type, Val};
use wrpc::wasmtime::{ValDecoder, ValEncoder};
use wrpc::{Decode, Receive as _};

use crate::take;

#[link(wasm_import_module = "env")]
unsafe extern "C" {
    fn client_error(ptr: *const u8, len: usize);
    fn client_result(value: *const u8, value_len: usize, results: *const u8, results_len: usize);
    /// Sends the request `head`, formatted like the `head` of `ledger_handle`
    /// but with an absolute URI, with `body`, then passes its response to
    /// `client_fetch_response(reply, ..)` or fails it with
    /// `client_fetch_error(reply, ..)`.
    fn client_fetch(
        head: *const u8,
        head_len: usize,
        body: *const u8,
        body_len: usize,
        reply: *mut u8,
    );
}

/// Fuel of a coordination script call by default, since nothing can interrupt
/// a call on this platform. It also pays for loading the inputs of the call and
/// for reading and snapshotting its outputs.
const DEFAULT_FUEL: u64 = 1_000_000_000;

const MULTIPLE_RESULTS: &str = "multiple results are not supported";

thread_local! {
    static CONTRACTS: RefCell<HashMap<[u8; 32], Rc<Compiled>>> = RefCell::default();
}
static CLIENT: OnceLock<Client<FetchTransport>> = OnceLock::new();
static ENTERED: AtomicBool = AtomicBool::new(false);
static FUEL: AtomicU64 = AtomicU64::new(0);

/// Contract compiled with the contracts it imports.
struct Compiled {
    wasm: Bytes,
    contract: CompiledContract,
    imports: HashMap<[u8; 32], Contract>,
}

#[derive(Default)]
struct Outcome {
    value: Vec<u8>,
    results: Bytes,
}

#[derive(Clone)]
struct FetchTransport;

impl Transport for FetchTransport {
    type Wrpc = TransportService<Self>;

    fn wrpc(&self) -> Self::Wrpc {
        TransportService(Self)
    }

    async fn request(
        &self,
        req: http::Request<Full<Bytes>>,
    ) -> anyhow::Result<(http::response::Parts, Bytes)> {
        let (parts, body) = req.into_parts();
        let Ok(body) = body.collect().await;
        let body = body.to_bytes();
        let mut head = format!("{} {}\n", parts.method, parts.uri).into_bytes();
        for (name, value) in &parts.headers {
            head.extend_from_slice(name.as_str().as_bytes());
            head.extend_from_slice(b": ");
            head.extend_from_slice(value.as_bytes());
            head.push(b'\n');
        }
        let (tx, rx) = oneshot::channel::<Result<(u16, Vec<u8>), String>>();
        let reply = Box::into_raw(Box::new(tx)).cast();
        unsafe { client_fetch(head.as_ptr(), head.len(), body.as_ptr(), body.len(), reply) };
        let res = rx.await.context("request dropped")?;
        let (status, body) = res
            .map_err(anyhow::Error::msg)
            .with_context(|| format!("failed to send request to `{}`", parts.uri))?;
        let res = http::Response::builder()
            .status(status)
            .body(())
            .with_context(|| {
                format!(
                    "invalid status `{status}` of the response from `{}`",
                    parts.uri
                )
            })?;
        let (parts, ()) = res.into_parts();
        Ok((parts, Bytes::from(body)))
    }
}

/// Decode a value of type `ty` from the front of `buf`.
fn decode(buf: &mut BytesMut, ty: Type) -> anyhow::Result<Val> {
    let mut dec = ValDecoder::new(ty).with_max_len(u32::MAX);
    let Some(v) = dec.decode(buf)? else {
        bail!("value incomplete");
    };
    ensure!(dec.is_complete(), "value contains pending values");
    Val::try_from(v).map_err(anyhow::Error::from)
}

fn report_error(err: &str) {
    unsafe { client_error(err.as_ptr(), err.len()) }
}

fn init() {
    static INIT: Once = Once::new();
    INIT.call_once(|| {
        disable_cranelift_profiler();
        panic::set_hook(Box::new(|info| report_error(&info.to_string())));
    });
}

fn report(res: anyhow::Result<Outcome>) -> i32 {
    match res {
        Ok(Outcome { value, results }) => {
            unsafe { client_result(value.as_ptr(), value.len(), results.as_ptr(), results.len()) };
            0
        }
        Err(err) => {
            report_error(&format!("{err:#}"));
            -1
        }
    }
}

fn run<T: Future<Output = anyhow::Result<Outcome>>>(
    op: impl FnOnce(&'static Client<FetchTransport>) -> T,
) -> i32 {
    init();
    if ENTERED.swap(true, Ordering::Relaxed) {
        report_error("client is busy or trapped");
        return -1;
    }
    let res = match CLIENT.get() {
        Some(client) => block_on(op(client)),
        None => Err(anyhow!("client not started")),
    };
    ENTERED.store(false, Ordering::Relaxed);
    report(res)
}

fn string(buf: Vec<u8>, what: &str) -> anyhow::Result<String> {
    String::from_utf8(buf).with_context(|| format!("{what} is not UTF-8"))
}

fn network(buf: Vec<u8>) -> anyhow::Result<Option<String>> {
    let network = string(buf, "network")?;
    Ok((!network.is_empty()).then_some(network))
}

fn signing_key(key: &[u8]) -> anyhow::Result<SigningKey> {
    SigningKey::try_from(key).context("signing key is not valid")
}

fn start(url: Vec<u8>, fuel: u64) -> anyhow::Result<Outcome> {
    let url = string(url, "URL")?;
    let url = url.parse::<http::Uri>().context("URL is not valid")?;
    let mut config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut config);
    configure_wasmtime(&mut config)?;
    config.consume_fuel(true);
    let engine = wasmtime::Engine::new(&config)?;
    let client = ClientBuilder::new(FetchTransport, url, engine).build();
    if CLIENT.set(client).is_err() {
        bail!("client already started");
    }
    FUEL.store(fuel, Ordering::Relaxed);
    Ok(Outcome::default())
}

/// Decode `imports`, a wRPC-encoded `list<list<u8>>` of components, by their
/// SHA-256 digest.
fn decode_imports(imports: Vec<u8>) -> anyhow::Result<HashMap<[u8; 32], Contract>> {
    let mut imports = BytesMut::from(&imports[..]);
    let Some(imported) = <Vec<Bytes> as Decode>::Decoder::default()
        .decode(&mut imports)
        .context("failed to decode imports")?
    else {
        bail!("imports incomplete");
    };
    ensure!(imports.is_empty(), "trailing imports");
    let imports = imported
        .into_iter()
        .map(|wasm| {
            let digest = Sha256::digest(&wasm).into();
            (
                digest,
                Contract {
                    contract: None,
                    wasm,
                },
            )
        })
        .collect();
    Ok(imports)
}

/// Get the contract with `contract` digest compiled, from the contracts
/// compiled before unless there are `imports`, or by compiling it from
/// `imports` or the ledger, resolving the contracts it imports from `imports`
/// or the ledger. Only contracts compiled without `imports` are kept.
async fn compiled(
    client: &Client<FetchTransport>,
    contract: &[u8],
    mut imports: HashMap<[u8; 32], Contract>,
) -> anyhow::Result<Rc<Compiled>> {
    let digest = <[u8; 32]>::try_from(contract).context("contract digest is not 32 bytes")?;
    let cacheable = imports.is_empty();
    if cacheable
        && let Some(compiled) = CONTRACTS.with_borrow(|contracts| contracts.get(&digest).cloned())
    {
        return Ok(compiled);
    }
    let wasm = match imports.remove(&digest) {
        Some(Contract { wasm, .. }) => wasm,
        None => runtime::Client::get_contract(client, digest).await?,
    };
    let contract = compile_contract(
        client,
        client.engine(),
        client.wizer(),
        &wasm,
        &digest,
        &mut imports,
    )
    .await?;
    let compiled = Rc::new(Compiled {
        wasm,
        contract,
        imports,
    });
    if cacheable {
        CONTRACTS.with_borrow_mut(|contracts| contracts.insert(digest, Rc::clone(&compiled)));
    }
    Ok(compiled)
}

fn describe(ty: &Type) -> anyhow::Result<Value> {
    let kind = |kind: &str| json!({ "kind": kind });
    let value = match ty {
        Type::Bool => kind("bool"),
        Type::S8 => kind("s8"),
        Type::U8 => kind("u8"),
        Type::S16 => kind("s16"),
        Type::U16 => kind("u16"),
        Type::S32 => kind("s32"),
        Type::U32 => kind("u32"),
        Type::S64 => kind("s64"),
        Type::U64 => kind("u64"),
        Type::Float32 => kind("f32"),
        Type::Float64 => kind("f64"),
        Type::Char => kind("char"),
        Type::String => kind("string"),
        Type::List(ty) => {
            let element = describe(&ty.ty())?;
            json!({ "kind": "list", "element": element })
        }
        Type::Record(ty) => {
            let fields = ty
                .fields()
                .map(|field| {
                    let ty = describe(&field.ty)?;
                    Ok(json!({ "name": field.name, "ty": ty }))
                })
                .collect::<anyhow::Result<Vec<_>>>()?;
            json!({ "kind": "record", "fields": fields })
        }
        Type::Tuple(ty) => {
            let elements = ty
                .types()
                .map(|ty| describe(&ty))
                .collect::<anyhow::Result<Vec<_>>>()?;
            json!({ "kind": "tuple", "elements": elements })
        }
        Type::Variant(ty) => {
            let cases = ty
                .cases()
                .map(|case| {
                    let ty = case.ty.as_ref().map(describe).transpose()?;
                    Ok(json!({ "name": case.name, "ty": ty }))
                })
                .collect::<anyhow::Result<Vec<_>>>()?;
            json!({ "kind": "variant", "cases": cases })
        }
        Type::Enum(ty) => json!({ "kind": "enum", "names": ty.names().collect::<Vec<_>>() }),
        Type::Option(ty) => {
            let some = describe(&ty.ty())?;
            json!({ "kind": "option", "some": some })
        }
        Type::Result(ty) => {
            let ok = ty.ok().as_ref().map(describe).transpose()?;
            let err = ty.err().as_ref().map(describe).transpose()?;
            json!({ "kind": "result", "ok": ok, "err": err })
        }
        Type::Flags(ty) => json!({ "kind": "flags", "names": ty.names().collect::<Vec<_>>() }),
        Type::Own(..) | Type::Borrow(..) => bail!("resources are not supported"),
        ty => bail!("type `{ty:?}` is not supported"),
    };
    Ok(value)
}

/// Describe the type `ty` of a coordination script parameter or result, of
/// type `script_ty` in the runtime.
fn describe_script(ty: &Type, script_ty: &ScriptValueType) -> anyhow::Result<Value> {
    ensure_supported(script_ty)?;
    match script_ty {
        ScriptValueType::Utxo => Ok(json!({ "kind": "utxo" })),
        _ => describe(ty),
    }
}

/// Fail if the client cannot pass or return values of type `ty`.
fn ensure_supported(ty: &ScriptValueType) -> anyhow::Result<()> {
    match ty {
        ScriptValueType::Utxo => Ok(()),
        ScriptValueType::Token => bail!("tokens are not supported"),
        ty if ty.has_handles() => bail!("nested UTXOs or tokens are not supported"),
        _ => Ok(()),
    }
}

fn signature<'a>(
    name: &str,
    params: impl IntoIterator<Item = (&'a str, anyhow::Result<Value>)>,
    mut results: impl Iterator<Item = anyhow::Result<Value>>,
) -> anyhow::Result<Value> {
    let params = params
        .into_iter()
        .map(|(name, ty)| {
            let ty = ty.with_context(|| format!("parameter `{name}`"))?;
            Ok(json!({ "name": name, "ty": ty }))
        })
        .collect::<anyhow::Result<Vec<_>>>()?;
    let result = results.next().transpose().context("result")?;
    ensure!(results.next().is_none(), MULTIPLE_RESULTS);
    Ok(json!({ "name": name, "params": params, "result": result }))
}

fn script_signature(name: &str, script: &CoordinationScriptExport) -> anyhow::Result<Value> {
    let ty = script.ty();
    signature(
        name,
        zip(ty.params(), script.params())
            .map(|((name, ty), script_ty)| (name, describe_script(&ty, script_ty))),
        zip(ty.results(), script.results()).map(|(ty, script_ty)| describe_script(&ty, script_ty)),
    )
}

/// The `signature` of the function `name`, or `{"name", "unsupported": reason}`
/// if it cannot be described.
fn listed(name: &str, signature: anyhow::Result<Value>) -> Value {
    signature.unwrap_or_else(|err| json!({ "name": name, "unsupported": format!("{err:#}") }))
}

async fn script_type(
    client: &Client<FetchTransport>,
    contract: Vec<u8>,
    script: Vec<u8>,
    imports: Vec<u8>,
) -> anyhow::Result<Outcome> {
    let name = string(script, "script name")?;
    let imports = decode_imports(imports)?;
    let compiled = compiled(client, &contract, imports).await?;
    let script = compiled.contract.get_coordination_script(&name)?;
    let signature = script_signature(&name, &script)?;
    let value = serde_json::to_vec(&signature)?;
    Ok(Outcome {
        value,
        ..Outcome::default()
    })
}

/// Whether `export` is a test, which `starstream test` runs.
fn is_test(export: &ComponentExtern) -> bool {
    export
        .external_id
        .is_some_and(|id| id.starts_with("starstream:test:"))
}

/// Describe the coordination scripts of `contract` without its tests.
fn list_scripts(engine: &wasmtime::Engine, contract: &CompiledContract) -> Vec<Value> {
    let ty = contract.ty();
    contract
        .coordination_scripts()
        .filter(|(name, ..)| {
            !ty.get_export(engine, name)
                .is_some_and(|export| is_test(&export))
        })
        .map(|(name, script)| {
            let signature = script
                .map_err(anyhow::Error::from)
                .and_then(|script| script_signature(name, &script));
            listed(name, signature)
        })
        .collect()
}

async fn scripts(client: &Client<FetchTransport>, contract: Vec<u8>) -> anyhow::Result<Outcome> {
    let compiled = compiled(client, &contract, HashMap::default()).await?;
    let scripts = list_scripts(client.engine(), &compiled.contract);
    let value = serde_json::to_vec(&scripts)?;
    Ok(Outcome {
        value,
        ..Outcome::default()
    })
}

async fn contract_scripts(
    client: &Client<FetchTransport>,
    wasm: Vec<u8>,
    imports: Vec<u8>,
) -> anyhow::Result<Outcome> {
    let mut imports = decode_imports(imports)?;
    let digest = Sha256::digest(&wasm).into();
    let contract = compile_contract(
        client,
        client.engine(),
        client.wizer(),
        &wasm,
        &digest,
        &mut imports,
    )
    .await?;
    let scripts = list_scripts(client.engine(), &contract);
    let value = serde_json::to_vec(&scripts)?;
    Ok(Outcome {
        value,
        ..Outcome::default()
    })
}

async fn utxo_methods(
    client: &Client<FetchTransport>,
    contract: Vec<u8>,
    instance: Vec<u8>,
) -> anyhow::Result<Outcome> {
    let instance = string(instance, "UTXO instance")?;
    let compiled = compiled(client, &contract, HashMap::default()).await?;
    let utxo = compiled
        .contract
        .get_utxo(&instance)
        .map_err(anyhow::Error::from)
        .with_context(|| format!("failed to get UTXO instance `{instance}`"))?;
    let methods = compiled
        .contract
        .utxo_methods(&utxo)
        .map(|(name, method)| {
            let name = name.strip_prefix("[method]utxo.").unwrap_or(name);
            let signature = method.map_err(anyhow::Error::from).and_then(|method| {
                let ty = method.ty();
                signature(
                    name,
                    ty.params().skip(1).map(|(name, ty)| (name, describe(&ty))),
                    ty.results().map(|ty| describe(&ty)),
                )
            });
            listed(name, signature)
        })
        .collect::<Vec<_>>();
    let value = serde_json::to_vec(&methods)?;
    Ok(Outcome {
        value,
        ..Outcome::default()
    })
}

#[allow(clippy::too_many_arguments)]
async fn call(
    client: &Client<FetchTransport>,
    contract: Vec<u8>,
    script: Vec<u8>,
    args: Vec<u8>,
    signer: Vec<u8>,
    nonce: Option<u64>,
    imports: Vec<u8>,
    cardano: CardanoCtx,
) -> anyhow::Result<Outcome> {
    let script = string(script, "script name")?;
    let imports = decode_imports(imports)?;
    let compiled = compiled(client, &contract, imports).await?;
    let mut contracts = compiled.imports.clone();
    let script = compiled.contract.get_coordination_script(&script)?;
    ensure!(script.results().len() <= 1, MULTIPLE_RESULTS);
    for ty in script.results() {
        ensure_supported(ty).context("result")?;
    }
    let ty = script.ty();
    let mut params = Vec::with_capacity(ty.params().len());
    let mut args = BytesMut::from(&args[..]);
    for ((name, ty), script_ty) in zip(ty.params(), script.params()) {
        ensure_supported(script_ty).with_context(|| format!("parameter `{name}`"))?;
        match script_ty {
            ScriptValueType::Utxo => {
                let Some(input) = <types::TransactionInput as Decode>::Decoder::default()
                    .decode(&mut args)
                    .with_context(|| format!("failed to decode input of parameter `{name}`"))?
                else {
                    bail!("input of parameter `{name}` incomplete");
                };
                params.push(TransactionInput::from(input).into());
            }
            _ => {
                let v = decode(&mut args, ty)
                    .with_context(|| format!("failed to decode parameter `{name}`"))?;
                params.push(v.into());
            }
        }
    }
    ensure!(args.is_empty(), "trailing arguments");
    let nonces = if signer.is_empty() {
        BTreeMap::default()
    } else {
        let signer = VerifyingKey::try_from(&signer[..]).context("signer key is not valid")?;
        let nonce = if let Some(nonce) = nonce {
            nonce
        } else {
            let nonce = client.get_account_nonce(&signer).await?;
            let nonce = nonce.unwrap_or_default();
            nonce.checked_add(1).context("account nonce exhausted")?
        };
        BTreeMap::from([(signer.to_bytes(), nonce)])
    };

    let mut results = vec![Val::Bool(false); ty.results().len()];
    let ctx = Ctx {
        cardano,
        ..Ctx::default()
    };
    let mut store = Store::new(client.engine(), ctx);
    store.set_fuel(FUEL.load(Ordering::Relaxed))?;
    let mut utxos = Vec::default();
    let (tx, ..) = call_coordination_script(
        &mut store,
        client,
        client.wizer(),
        &compiled.contract,
        &compiled.wasm,
        &script,
        &mut contracts,
        params,
        nonces,
        &mut results,
        &mut utxos,
        None,
    )
    .await?;

    resolve_utxo_results(&mut store, &utxos, zip(&mut results, script.results()))?;
    let tx = minicbor::to_vec(&tx).context("failed to encode transaction")?;
    let mut buf = BytesMut::default();
    for ((result, ty), script_ty) in zip(zip(&results, ty.results()), script.results()) {
        let ty = match script_ty {
            ScriptValueType::Utxo => Type::U32,
            _ => ty,
        };
        ValEncoder::new(ty)
            .encode(result, &mut buf)
            .map_err(anyhow::Error::from)
            .context("failed to encode result")?;
    }
    Ok(Outcome {
        value: tx,
        results: buf.freeze(),
    })
}

async fn fund(
    client: &Client<FetchTransport>,
    key: Vec<u8>,
    account: Vec<u8>,
    amount: u64,
    network: Vec<u8>,
    nonce: Option<u64>,
) -> anyhow::Result<Outcome> {
    let key = signing_key(&key)?;
    let account = VerifyingKey::try_from(&account[..]).context("account key is not valid")?;
    let network = self::network(network)?;
    let (network, nonce) = try_join!(client.resolve_network(network), async {
        match nonce {
            Some(nonce) => Ok(nonce),
            None => client.next_admin_nonce().await,
        }
    })?;
    client.fund(key, &network, nonce, &account, amount).await?;
    Ok(Outcome::default())
}

async fn publish(
    client: &Client<FetchTransport>,
    key: Vec<u8>,
    wasm: Vec<u8>,
    network: Vec<u8>,
    nonce: Option<u64>,
) -> anyhow::Result<Outcome> {
    let key = signing_key(&key)?;
    let network = self::network(network)?;
    let (network, nonce) = try_join!(client.resolve_network(network), async {
        match nonce {
            Some(nonce) => Ok(nonce),
            None => client.next_account_nonce(&key.verifying_key()).await,
        }
    })?;
    let digest = client.publish_contract(key, &network, nonce, wasm).await?;
    Ok(Outcome {
        value: digest.into(),
        ..Outcome::default()
    })
}

async fn transact(
    client: &Client<FetchTransport>,
    key: Vec<u8>,
    tx: Vec<u8>,
    network: Vec<u8>,
) -> anyhow::Result<Outcome> {
    let tx: Transaction = minicbor::decode(&tx).context("failed to decode transaction")?;
    let key = signing_key(&key)?;
    let network = self::network(network)?;
    let network = client.resolve_network(network).await?;
    let digest = client.transact(key, &network, tx).await?;
    Ok(Outcome {
        value: digest.into(),
        ..Outcome::default()
    })
}

/// Allocate `len` uninitialized bytes to be written in full and passed to
/// another export, which takes ownership.
#[unsafe(no_mangle)]
pub extern "C" fn client_alloc(len: usize) -> *mut u8 {
    init();
    Box::into_raw(Box::<[u8]>::new_uninit_slice(len)).cast()
}

/// Send requests to the ledger HTTP API at the base `url` and run each
/// coordination script call, including loading its inputs and reading and
/// snapshotting its outputs, with `fuel` units of fuel if `has_fuel` is not 0
/// and [`DEFAULT_FUEL`] otherwise.
///
/// # Safety
///
/// `url` must be the result of `client_alloc(len)`, written in full.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn client_start(url: *mut u8, len: usize, fuel: u64, has_fuel: u32) -> i32 {
    let url = unsafe { take(url, len) };
    let fuel = if has_fuel != 0 { fuel } else { DEFAULT_FUEL };
    init();
    report(start(url, fuel))
}

/// Get the type of the coordination script `script` of the contract with
/// `contract` digest, as the value of the outcome, JSON-encoded as
/// `{"name", "params": [{"name", "ty"}...], "result": ty | null}`, each type an
/// object with a `kind`: a primitive (`bool`, `s8` to `u64`), `record` with
/// `fields`, `tuple` with `elements`, `variant` with `cases`, `option` with
/// `some`, `result` with `ok` and `err`, or `utxo` for UTXOs.
/// The contract and the contracts it imports are resolved from the components
/// in `imports`, a wRPC-encoded `list<list<u8>>`, by their SHA-256 digest, and
/// fetched from the ledger otherwise.
/// The client keeps the contracts it compiles without `imports`.
///
/// # Safety
///
/// `contract`, `script` and `imports` must be results of `client_alloc`,
/// written in full, with their lengths.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn client_script_type(
    contract: *mut u8,
    contract_len: usize,
    script: *mut u8,
    script_len: usize,
    imports: *mut u8,
    imports_len: usize,
) -> i32 {
    let contract = unsafe { take(contract, contract_len) };
    let script = unsafe { take(script, script_len) };
    let imports = unsafe { take(imports, imports_len) };
    run(|client| script_type(client, contract, script, imports))
}

/// Get the coordination scripts of the contract with `contract` digest, as the
/// value of the outcome, a JSON-encoded array of
/// `{"name", "params", "result"}` without the tests of the contract, described
/// like by `client_script_type`, or
/// `{"name", "unsupported"}` with the reason the client cannot call it.
///
/// # Safety
///
/// `contract` must be the result of `client_alloc(len)`, written in full.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn client_scripts(contract: *mut u8, len: usize) -> i32 {
    let contract = unsafe { take(contract, len) };
    run(|client| scripts(client, contract))
}

/// Get the coordination scripts of the contract `wasm`, which need not be
/// published, compiled with the contracts it imports, described like by
/// `client_scripts`. Imports are resolved from the components in `imports`,
/// a wRPC-encoded `list<list<u8>>`, by their SHA-256 digest, and fetched from
/// the ledger otherwise.
///
/// # Safety
///
/// `wasm` and `imports` must be results of `client_alloc`, written in full,
/// with their lengths.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn client_contract_scripts(
    wasm: *mut u8,
    wasm_len: usize,
    imports: *mut u8,
    imports_len: usize,
) -> i32 {
    let wasm = unsafe { take(wasm, wasm_len) };
    let imports = unsafe { take(imports, imports_len) };
    run(|client| contract_scripts(client, wasm, imports))
}

/// Get the methods of the UTXOs of the instance `instance` of the contract with
/// `contract` digest, as the value of the outcome, a JSON-encoded array of
/// `{"name", "params", "result"}` without the UTXO itself, described like by
/// `client_script_type` but without `utxo` and with the primitives `f32`,
/// `f64`, `char` and `string`, `list` with an `element`, and `enum` or `flags`
/// with `names`, or `{"name", "unsupported"}` with the reason the client cannot
/// call it.
///
/// # Safety
///
/// `contract` and `instance` must be results of `client_alloc`, written in
/// full, with their lengths.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn client_utxo_methods(
    contract: *mut u8,
    contract_len: usize,
    instance: *mut u8,
    instance_len: usize,
) -> i32 {
    let contract = unsafe { take(contract, contract_len) };
    let instance = unsafe { take(instance, instance_len) };
    run(|client| utxo_methods(client, contract, instance))
}

/// Call the coordination script `script` of the contract with `contract`
/// digest with the Cardano context `cardano_block_height` and
/// `cardano_current_slot` and the wRPC-encoded arguments `args`, each UTXO
/// argument encoded as a `transaction-input` of the ledger WIT, resolving
/// contracts like `client_script_type` with `imports`. Unless empty, `signer`
/// is the public key whose nonce the transaction carries: `nonce` if
/// `has_nonce` is not 0, defaulting to the one following the last one used by
/// the key. The outcome carries the CBOR-encoded transaction the call
/// produces, without signing or submitting it, as its value, and the
/// wRPC-encoded result, if any, a UTXO result encoded as the index of its
/// transaction output, as its results.
///
/// # Safety
///
/// `contract`, `script`, `args`, `signer` and `imports` must be results of
/// `client_alloc`, written in full, with their lengths.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn client_call(
    contract: *mut u8,
    contract_len: usize,
    script: *mut u8,
    script_len: usize,
    args: *mut u8,
    args_len: usize,
    signer: *mut u8,
    signer_len: usize,
    nonce: u64,
    has_nonce: u32,
    imports: *mut u8,
    imports_len: usize,
    cardano_block_height: i64,
    cardano_current_slot: i64,
) -> i32 {
    let contract = unsafe { take(contract, contract_len) };
    let script = unsafe { take(script, script_len) };
    let args = unsafe { take(args, args_len) };
    let signer = unsafe { take(signer, signer_len) };
    let nonce = (has_nonce != 0).then_some(nonce);
    let imports = unsafe { take(imports, imports_len) };
    let cardano = CardanoCtx {
        block_height: cardano_block_height,
        current_slot: cardano_current_slot,
    };
    run(|client| {
        call(
            client, contract, script, args, signer, nonce, imports, cardano,
        )
    })
}

/// Credit the account with key `account` with `amount`, signed by the admin
/// signing key `key`, for `network`, defaulting to the ledger's if empty, with
/// `nonce` if `has_nonce` is not 0, defaulting to the one following the last
/// admin nonce.
///
/// # Safety
///
/// `key`, `account` and `network` must be results of `client_alloc`, written
/// in full, with their lengths.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn client_fund(
    key: *mut u8,
    key_len: usize,
    account: *mut u8,
    account_len: usize,
    amount: u64,
    network: *mut u8,
    network_len: usize,
    nonce: u64,
    has_nonce: u32,
) -> i32 {
    let key = unsafe { take(key, key_len) };
    let account = unsafe { take(account, account_len) };
    let network = unsafe { take(network, network_len) };
    let nonce = (has_nonce != 0).then_some(nonce);
    run(|client| fund(client, key, account, amount, network, nonce))
}

/// Publish the contract `wasm`, signed by the signing key `key`, for
/// `network`, defaulting to the ledger's if empty, with `nonce` if
/// `has_nonce` is not 0, defaulting to the one following the last nonce of
/// the key. The outcome carries the digest of the contract as its value.
///
/// # Safety
///
/// `key`, `wasm` and `network` must be results of `client_alloc`, written in
/// full, with their lengths.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn client_publish(
    key: *mut u8,
    key_len: usize,
    wasm: *mut u8,
    wasm_len: usize,
    network: *mut u8,
    network_len: usize,
    nonce: u64,
    has_nonce: u32,
) -> i32 {
    let key = unsafe { take(key, key_len) };
    let wasm = unsafe { take(wasm, wasm_len) };
    let network = unsafe { take(network, network_len) };
    let nonce = (has_nonce != 0).then_some(nonce);
    run(|client| publish(client, key, wasm, network, nonce))
}

/// Submit the CBOR-encoded transaction `tx`, signed by the signing key `key`,
/// for `network`, defaulting to the ledger's if empty. The outcome carries the
/// digest of the transaction as its value.
///
/// # Safety
///
/// `key`, `tx` and `network` must be results of `client_alloc`, written in
/// full, with their lengths.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn client_transact(
    key: *mut u8,
    key_len: usize,
    tx: *mut u8,
    tx_len: usize,
    network: *mut u8,
    network_len: usize,
) -> i32 {
    let key = unsafe { take(key, key_len) };
    let tx = unsafe { take(tx, tx_len) };
    let network = unsafe { take(network, network_len) };
    run(|client| transact(client, key, tx, network))
}

/// Pass the Ed25519 public key of the secret key `key` to `client_result` as
/// its value. Unlike the operations, it does not suspend.
///
/// # Safety
///
/// `key` must be the result of `client_alloc(len)`, written in full.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn client_public_key(key: *mut u8, len: usize) -> i32 {
    let key = unsafe { take(key, len) };
    init();
    report(signing_key(&key).map(|key| Outcome {
        value: key.verifying_key().to_bytes().into(),
        ..Outcome::default()
    }))
}

/// Pass the response with `status` and `body` to `reply`.
///
/// # Safety
///
/// `reply` must have been passed to `client_fetch` and not answered yet, and
/// `body` must be the result of `client_alloc(len)`, written in full.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn client_fetch_response(
    reply: *mut u8,
    status: u16,
    body: *mut u8,
    len: usize,
) {
    let reply =
        unsafe { Box::from_raw(reply.cast::<oneshot::Sender<Result<(u16, Vec<u8>), String>>>()) };
    let body = unsafe { take(body, len) };
    _ = reply.send(Ok((status, body)));
}

/// Fail `reply` with the UTF-8 message `err`.
///
/// # Safety
///
/// `reply` must have been passed to `client_fetch` and not answered yet, and
/// `err` must be the result of `client_alloc(len)`, written in full.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn client_fetch_error(reply: *mut u8, err: *mut u8, len: usize) {
    let reply =
        unsafe { Box::from_raw(reply.cast::<oneshot::Sender<Result<(u16, Vec<u8>), String>>>()) };
    let err = unsafe { take(err, len) };
    _ = reply.send(Err(String::from_utf8_lossy(&err).into_owned()));
}
