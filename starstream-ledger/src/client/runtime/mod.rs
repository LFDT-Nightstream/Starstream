use core::iter::zip;
use core::mem;
use core::ops::Deref;
use core::pin::Pin;

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::sync::Arc;

use bytes::{Bytes, BytesMut};
use sha2::{Digest as _, Sha256};
use starstream_runtime::bindings::starstream;
use starstream_runtime::{
    CoordinationScriptExport, CoordinationScriptImport, ScriptValueType, StarstreamCtx, Token,
    TokenImport, Utxo, UtxoContext, UtxoExport, UtxoImport,
    get_coordination_script_instance_import, token_imports, utxo_imports,
};
use tokio_util::codec::Encoder as _;
use tracing::error;
use wasmtime::component::{Component, Resource, ResourceAny, ResourceTable, Type, Val, types};
use wasmtime::error::Context as _;
use wasmtime::{AsContextMut as _, Engine, Store, StoreContextMut, bail, ensure, format_err};
use wasmtime_wizer::{WasmtimeWizerComponent, Wizer};
use wrpc::wasmtime::ValEncoder;

use crate::client::CoordinationScriptArg;
use crate::runtime::{apply_state, parse_state};
use crate::wrpc::unpack_val;
use crate::{
    CardanoCtx, CoroutineId, TokenId, TokenOrigin, Transaction, TransactionEvent, TransactionInput,
    TransactionOutput, TransactionToken, coroutine_seed, encode_digest, parse_digest,
};

#[cfg(feature = "proving")]
mod proving;
#[cfg(feature = "proving")]
mod transaction_proof;
#[cfg(feature = "proving")]
pub use transaction_proof::{attach_proof, verify_transaction_proof};

#[cfg(feature = "proving")]
pub use proving::{TracedCall, VerificationSource, prepare_verification, prove};
#[cfg(feature = "proving")]
pub use starstream_proving_runtime::{
    CapturedExecution, Engine as ProofEngine, PreparedVerification, ProofPhaseTimings,
    ProofTimings, TransactionProof, TransactionProver, WasmProofTimings,
};

/// Without the proving backend, callers can only pass `None` as the prover.
#[cfg(not(feature = "proving"))]
pub enum TransactionProver {}

/// The tracing result when proving is disabled.
#[cfg(not(feature = "proving"))]
pub type TracedCall = ();

/// Contract compiled from the instrumented component bytes
#[derive(Clone)]
pub struct CompiledContract {
    pub contract: starstream_runtime::Contract<Ctx>,
    pub instrumented: Bytes,
}

impl Deref for CompiledContract {
    type Target = starstream_runtime::Contract<Ctx>;

    fn deref(&self) -> &Self::Target {
        &self.contract
    }
}

#[derive(Clone)]
pub struct Contract {
    pub contract: Option<CompiledContract>,
    pub wasm: Bytes,
}

pub trait Client {
    /// Get Wasm of the contract corresponding to `digest`
    fn get_contract(&self, digest: [u8; 32]) -> impl Future<Output = anyhow::Result<Bytes>>;

    /// Get [TransactionOutput] of the UTXO corresponding to `input`
    fn get_input_utxo(
        &self,
        input: &TransactionInput,
    ) -> impl Future<Output = anyhow::Result<TransactionOutput>>;
}

/// Instrument and compile `wasm`, compiling the imports missing from `imports` via `client`
///
/// `digest` is the contract's digest, encoded into its `external_id`; it is not checked against
/// `wasm`, which may carry applied state.
pub async fn compile_contract(
    client: &(impl Client + ?Sized),
    engine: &Engine,
    wizer: &Wizer,
    wasm: &[u8],
    digest: &[u8; 32],
    imports: &mut HashMap<[u8; 32], Contract>,
) -> wasmtime::Result<CompiledContract> {
    struct ContractLookup<'a>(pub &'a HashMap<[u8; 32], Contract>);
    impl starstream_runtime::ContractLookup<Ctx> for ContractLookup<'_> {
        fn get_contract(
            &self,
            external_id: &str,
        ) -> wasmtime::Result<starstream_runtime::Contract<Ctx>> {
            let digest = parse_digest(external_id)?;
            let contract = self.0.get(&digest).with_context(|| {
                error!(external_id, "unresolved contract import");
                format!("contract identified by `external-id` `{external_id}` not found")
            })?;
            let contract = contract.contract.as_ref().with_context(|| {
                error!(external_id, "uncompiled contract import");
                format!("contract identified by `external-id` `{external_id}` was not compiled")
            })?;
            Ok(contract.contract.clone())
        }
    }

    let (.., instrumented) = wizer
        .instrument_component(wasm)
        .context("failed to instrument component")?;
    let component =
        Component::from_binary(engine, &instrumented).context("failed to compile component")?;
    let ty = component.component_type();
    let script_instance = get_coordination_script_instance_import(engine, &ty);
    let script_external_ids = script_instance.as_ref().map(|instance| {
        instance
            .coordination_scripts()
            .map(|import| import.map(|CoordinationScriptImport { external_id, .. }| external_id))
    });
    let utxo_external_ids = utxo_imports(engine, &ty)
        .map(|import| import.map(|UtxoImport { external_id, .. }| external_id));
    let token_external_ids = token_imports(engine, &ty)
        .map(|import| import.map(|TokenImport { external_id, .. }| external_id));
    for external_id in utxo_external_ids
        .chain(token_external_ids)
        .chain(script_external_ids.into_iter().flatten())
    {
        let external_id = external_id?;
        let digest = parse_digest(external_id).with_context(|| {
            format!("failed to parse `external-id` `{external_id}` as a digest")
        })?;
        compile_import(client, engine, wizer, digest, imports).await?;
    }
    let contract = starstream_runtime::Contract::new(
        &component,
        &encode_digest(digest),
        ContractLookup(imports),
    )?;
    Ok(CompiledContract {
        contract,
        instrumented: instrumented.into(),
    })
}

async fn compile_import(
    client: &(impl Client + ?Sized),
    engine: &Engine,
    wizer: &Wizer,
    digest: [u8; 32],
    imports: &mut HashMap<[u8; 32], Contract>,
) -> wasmtime::Result<CompiledContract> {
    let wasm = match imports.get(&digest) {
        Some(Contract {
            contract: Some(contract),
            ..
        }) => return Ok(contract.clone()),
        Some(Contract {
            contract: None,
            wasm,
        }) => wasm.clone(),
        None => client
            .get_contract(digest)
            .await
            .map_err(wasmtime::Error::from_anyhow)
            .with_context(|| format!("failed to get contract `{}`", encode_digest(&digest)))?,
    };
    let contract = Box::pin(compile_contract(
        client, engine, wizer, &wasm, &digest, imports,
    ))
    .await?;
    imports.insert(
        digest,
        Contract {
            contract: Some(contract.clone()),
            wasm,
        },
    );
    Ok(contract)
}

/// Call the coordination script `export` exported by `contract` with `args`,
/// loading UTXO arguments through `client`.
/// A value cannot fill a UTXO or token parameter, a UTXO fills only a UTXO
/// parameter, the same input cannot be passed twice, and token parameters cannot be filled.
/// The call fails if a minted or detached token is neither attached nor burned, or a UTXO's
/// coroutine ends while it holds tokens.
///
/// A token attached to a UTXO argument is loaded only when a script detaches it, which fails if
/// its contract is not available. Otherwise it stays attached with its storage unchanged.
///
/// `nonces` are the transaction's, one per signer. The coroutines the call creates are
/// identified by their [coroutine_seed] and indices continuing from [Ctx::next_coroutine].
///
/// `wasm` must be the original component bytes `contract` was compiled from,
/// and `contract` must have been compiled with the [encode_digest] of `wasm`'s
/// digest as `external_id`.
/// With proving enabled, the tracing result includes the loaded program sources
/// needed for independent verification preparation.
///
/// Supplying a prover attaches a proof and propagates tracing and proving errors.
/// Otherwise the trace check is best-effort and its result accompanies the transaction.
///
/// A failed call can leave entries in `store`'s resource table, so use a fresh `Store` after an
/// error.
#[allow(clippy::too_many_arguments)]
pub async fn call_coordination_script(
    store: &mut Store<Ctx>,
    client: &(impl Client + ?Sized),
    wizer: &Wizer,
    contract: &CompiledContract,
    wasm: &[u8],
    export: &CoordinationScriptExport,
    imports: &mut HashMap<[u8; 32], Contract>,
    args: Vec<CoordinationScriptArg>,
    nonces: BTreeMap<[u8; 32], u64>,
    results: &mut [Val],
    utxos: &mut Vec<Utxo<Arc<std::sync::Mutex<UtxoCtx>>>>,
    prover: Option<&mut TransactionProver>,
) -> wasmtime::Result<(Transaction, wasmtime::Result<TracedCall>)> {
    let cx = store.data_mut();
    cx.next_coroutine.seed = coroutine_seed(&nonces);
    cx.required_signers.clear();
    cx.events.clear();
    cx.outputs.clear();
    cx.tokens.clear();
    cx.burned_tokens.clear();
    cx.stored_tokens.clear();
    cx.next_token = 0;
    cx.starstream = StarstreamCtx::default();
    #[cfg(feature = "proving")]
    {
        cx.traces = starstream_proving_runtime::WasmtimeTraceRegistry::default();
    }
    let args_len = args.len();
    let param_len = export.ty().params().len();
    ensure!(
        args_len == param_len,
        "argument length mismatch, expected: {param_len}, got: {args_len}"
    );
    let mut utxo_inputs = BTreeSet::default();
    for (arg, ((name, ..), ty)) in zip(&args, zip(export.ty().params(), export.params())) {
        match arg {
            CoordinationScriptArg::Val(..) => match ty {
                ScriptValueType::Utxo => bail!("parameter `{name}` takes a UTXO"),
                ScriptValueType::Token => bail!("parameter `{name}` takes a token"),
                _ => {}
            },
            CoordinationScriptArg::Utxo(input) => {
                ensure!(
                    *ty == ScriptValueType::Utxo,
                    "parameter `{name}` does not take a UTXO"
                );
                ensure!(
                    utxo_inputs.insert(input),
                    "input `{}:{}` is passed to more than one parameter",
                    encode_digest(&input.transaction),
                    input.index,
                );
            }
        }
    }

    let engine = contract.component().engine();
    let digest: [u8; 32] = Sha256::digest(wasm).into();
    let external_id = encode_digest(&digest);
    ensure!(
        contract.external_id() == external_id,
        "contract external id mismatch, expected: {external_id}, got: {}",
        contract.external_id()
    );
    #[cfg(feature = "proving")]
    let mut tracing = proving::Tracing::new(store, contract, digest, export, imports, &args);
    let instance = contract.instantiate(&mut *store).await?;

    let mut inputs = Vec::default();
    let mut params = Vec::with_capacity(param_len);
    for arg in args {
        let v = match arg {
            CoordinationScriptArg::Val(v) => v,
            CoordinationScriptArg::Utxo(input) => {
                let utxo = client
                    .get_input_utxo(&input)
                    .await
                    .map_err(wasmtime::Error::from_anyhow)?;
                let wasm = if utxo.contract == digest {
                    apply_state(wasm, &utxo.state).map_err(wasmtime::Error::from_anyhow)?
                } else if let Some(Contract { wasm, .. }) = imports.get(&utxo.contract) {
                    apply_state(wasm, &utxo.state).map_err(wasmtime::Error::from_anyhow)?
                } else {
                    let wasm = client
                        .get_contract(utxo.contract)
                        .await
                        .map_err(wasmtime::Error::from_anyhow)?;
                    imports.insert(
                        utxo.contract,
                        Contract {
                            contract: None,
                            wasm: wasm.clone(),
                        },
                    );
                    apply_state(&wasm, &utxo.state).map_err(wasmtime::Error::from_anyhow)?
                };
                let mut token_contracts = Vec::with_capacity(utxo.tokens.len());
                for token in &utxo.tokens {
                    let contract = if token.contract == digest {
                        Ok(contract.clone())
                    } else {
                        compile_import(client, engine, wizer, token.contract, &mut *imports).await
                    };
                    token_contracts.push(contract);
                }
                let contract =
                    compile_contract(client, engine, wizer, &wasm, &utxo.contract, &mut *imports)
                        .await?;
                #[cfg(feature = "proving")]
                tracing.register_input(
                    store,
                    &contract,
                    utxo.contract,
                    imports,
                    params.len(),
                    &utxo,
                );
                let utxo_export = contract.get_utxo(&utxo.instance)?;
                let storage_export = utxo_export.storage().context("UTXO has no storage")?;
                let storage = unpack_val(Type::Record(storage_export.ty().clone()), &utxo.storage)
                    .context("failed to decode UTXO storage")?;
                let index = u32::try_from(inputs.len())?;
                let stored_tokens = zip(utxo.tokens, token_contracts)
                    .map(|(token, contract)| {
                        let origin = match token.origin {
                            TokenOrigin::Minted(index) => TokenOrigin::Carried(TokenId {
                                transaction: input.transaction,
                                index,
                            }),
                            origin @ TokenOrigin::Carried(..) => origin,
                        };
                        let token = TransactionToken { origin, ..token };
                        StoredToken { token, contract }
                    })
                    .collect();
                store.data_mut().stored_tokens.insert(index, stored_tokens);
                let cx = Arc::new(std::sync::Mutex::new(UtxoCtx {
                    export: utxo_export.clone(),
                    methods: utxo.methods.into_iter().collect(),
                    input: Some(index),
                    coroutine: utxo.coroutine,
                }));
                let cx = UtxoContext::new(utxo.coroutine.seed, utxo.coroutine.index, cx);
                let contract = contract.instantiate(&mut *store).await?;
                let utxo = contract
                    .load_utxo(&mut *store, &utxo_export, storage_export, cx, storage)
                    .await?;
                let Ctx { table, outputs, .. } = store.data_mut();
                outputs.push(utxo.clone());
                let utxo = table.push(utxo)?;
                let utxo = utxo.try_into_resource_any(&mut *store)?;
                inputs.push(input);
                Val::Resource(utxo)
            }
        };
        params.push(v);
    }
    instance
        .call_coordination_script(&mut *store, export, &params, results)
        .await?;
    let Ctx {
        outputs, events, ..
    } = store.data_mut();
    let events = mem::take(events);
    // Snapshotting grows memory outside the trace; read all storage first
    // so the Wasm proof sees no unexplained memory-size change.
    let mut pending_outputs = Vec::with_capacity(outputs.len());
    for utxo in mem::take(outputs) {
        let attached_tokens = utxo.tokens()?;
        let (cx, stored_tokens) = {
            let cx = lock(utxo.context())?;
            let stored_tokens = cx
                .input
                .and_then(|input| store.data_mut().stored_tokens.remove(&input))
                .unwrap_or_default();
            if utxo.has_ended() {
                ensure!(
                    stored_tokens.is_empty() && attached_tokens.is_empty(),
                    "UTXO `{}` ended with tokens attached",
                    utxo.instance_name()
                );
                continue;
            }
            (cx.clone(), stored_tokens)
        };
        let storage = if let Some(export) = cx.export.storage() {
            let storage = utxo.storage(export).call_get(&mut *store).await?;
            let mut buf = BytesMut::new();
            ValEncoder::new(Type::Record(export.ty().clone()))
                .encode(&Val::Record(storage), &mut buf)
                .context("failed to encode storage")?;
            buf.to_vec().into()
        } else {
            Box::default()
        };
        let mut tokens: Vec<_> = stored_tokens
            .into_iter()
            .map(|StoredToken { token, .. }| token)
            .collect();
        for token in attached_tokens {
            let token_digest = parse_digest(token.external_id())?;
            let export = token.export::<Ctx>()?;
            let storage = token
                .storage(export.storage())
                .call_get(&mut *store)
                .await?;
            let mut buf = BytesMut::default();
            ValEncoder::new(Type::Record(export.storage().ty().clone()))
                .encode(&Val::Record(storage), &mut buf)
                .context("failed to encode token storage")?;
            let origin = store
                .data_mut()
                .take_token(token.resource())
                .with_context(|| format!("unknown `{}` token attached", token.instance_name()))?;
            tokens.push(TransactionToken {
                contract: token_digest,
                instance: token.instance_name().as_ref().into(),
                storage: buf.to_vec().into(),
                origin,
            });
        }
        pending_outputs.push((utxo, cx, storage, tokens));
    }
    if let Some((.., token)) = store.data().tokens.first() {
        bail!(
            "`{}` token must be attached to a UTXO or burned",
            token.instance_name()
        );
    }
    let mut tx_outputs = Vec::with_capacity(pending_outputs.len());
    for (utxo, cx, storage, tokens) in pending_outputs {
        let mut instance = WasmtimeWizerComponent {
            store,
            instance: utxo.instance(),
        };
        let utxo_digest = parse_digest(utxo.external_id())?;
        let wasm = if utxo_digest == digest {
            wasm
        } else {
            let Contract { wasm, .. } = imports
                .get(&utxo_digest)
                .with_context(|| format!("`{}` import not found", encode_digest(&utxo_digest)))?;
            wasm
        };
        let (wizer_cx, ..) = wizer.instrument_component(wasm)?;
        let wasm = wizer.snapshot_component(&wizer_cx, &mut instance).await?;
        let state = parse_state(&wasm)
            .collect::<anyhow::Result<_>>()
            .map_err(wasmtime::Error::from_anyhow)
            .context("failed to parse UTXO state")?;
        let mut methods = BTreeSet::default();
        for &(a, b, c, d) in &cx.methods {
            methods.insert((a, b, c, d));
        }
        tx_outputs.push(TransactionOutput {
            contract: utxo_digest,
            instance: utxo.instance_name().as_ref().into(),
            methods,
            storage,
            state,
            input: cx.input,
            coroutine: cx.coroutine,
            tokens,
        });
        utxos.push(utxo);
    }
    #[cfg(not(feature = "proving"))]
    let execution = {
        let _ = prover;
        Ok(())
    };
    #[cfg(feature = "proving")]
    let execution = tracing.check(store, export);
    let transaction = Transaction {
        inputs,
        outputs: tx_outputs,
        events,
        proof: Box::default(),
        nonces,
        required_signers: mem::take(&mut store.data_mut().required_signers),
        burned_tokens: mem::take(&mut store.data_mut().burned_tokens),
    };
    #[cfg(feature = "proving")]
    if let Some(prover) = prover {
        let mut call = execution.context("failed to check execution trace")?;
        let (proof, timings) =
            prove(store, &call.execution, prover).context("failed to prove transaction")?;
        let mut transaction = transaction;
        let sizes = attach_proof(
            &mut transaction,
            digest,
            export.name(),
            &call.execution.transaction.statement,
            &proof,
        )
        .map_err(wasmtime::Error::from_anyhow)
        .context("failed to attach transaction proof")?;
        call.proof_stats = Some((timings, sizes));
        return Ok((transaction, Ok(call)));
    }
    Ok((transaction, execution))
}

/// Replace each result of a [`call_coordination_script`] call, paired with
/// its type, that is a UTXO by the index of its output in `utxos`, as a `u32`.
pub fn resolve_utxo_results<'a>(
    store: &mut Store<Ctx>,
    utxos: &[Utxo<Arc<std::sync::Mutex<UtxoCtx>>>],
    results: impl IntoIterator<Item = (&'a mut Val, &'a ScriptValueType)>,
) -> wasmtime::Result<()> {
    for (result, ty) in results {
        if *ty != ScriptValueType::Utxo {
            continue;
        }
        let Val::Resource(utxo) = *result else {
            bail!("UTXO result is not a resource")
        };
        let utxo = utxo
            .try_into_resource(&mut *store)
            .context("result resource is not a UTXO")?;
        let utxo: &Utxo<Arc<std::sync::Mutex<UtxoCtx>>> = store
            .data()
            .table
            .get(&utxo)
            .context("result UTXO not found")?;
        let i = utxos
            .iter()
            .position(|out| utxo.resource() == out.resource())
            .context("failed to identify result resource")?;
        let i = u32::try_from(i).context("too many UTXOs")?;
        *result = Val::U32(i);
    }
    Ok(())
}

#[derive(Default)]
pub struct Ctx {
    // TODO: replace u64 with a proper public key type eventually
    // that requires changing the compiler and the std wit import
    pub required_signers: BTreeSet<u64>,
    pub table: ResourceTable,
    pub starstream: StarstreamCtx,
    pub events: Vec<TransactionEvent>,
    pub outputs: Vec<starstream_runtime::Utxo<<Self as starstream_runtime::Host>::UtxoContext>>,
    /// The ID of the next coroutine created.
    pub next_coroutine: CoroutineId,
    /// Tokens loaded or minted in this transaction, until burned or recorded on an output.
    pub tokens: Vec<(TokenOrigin, Token)>,
    /// Loaded tokens burned in this transaction.
    pub burned_tokens: Vec<TokenId>,
    /// Tokens attached to each input that are not loaded, most recently attached last.
    pub stored_tokens: HashMap<u32, Vec<StoredToken>>,
    /// The mint index of the next token minted.
    pub next_token: u32,
    #[cfg(feature = "proving")]
    pub traces: starstream_proving_runtime::WasmtimeTraceRegistry,
    pub cardano: CardanoCtx,
}

impl Ctx {
    fn take_token(&mut self, resource: ResourceAny) -> Option<TokenOrigin> {
        let index = self
            .tokens
            .iter()
            .position(|(.., token)| token.resource() == resource)?;
        let (origin, ..) = self.tokens.swap_remove(index);
        Some(origin)
    }
}

/// Token attached to an input that is loaded when it is detached.
pub struct StoredToken {
    pub token: TransactionToken,
    /// The token's contract, or why it is not available.
    pub contract: wasmtime::Result<CompiledContract>,
}

impl StoredToken {
    async fn load(self, store: &mut StoreContextMut<'_, Ctx>) -> wasmtime::Result<Token> {
        let contract = self.contract?;
        let export = contract.get_token(&self.token.instance)?;
        let ty = Type::Record(export.storage().ty().clone());
        let storage =
            unpack_val(ty, &self.token.storage).context("failed to decode token storage")?;
        let Val::Record(storage) = storage else {
            bail!("token storage is not a record")
        };
        let instance = contract.instantiate(&mut *store).await?;
        instance
            .load_token(store, &export, export.storage(), storage)
            .await
    }
}

#[derive(Clone, Debug)]
pub struct UtxoCtx {
    pub export: UtxoExport,
    pub methods: HashSet<(u64, u64, u64, u64)>,
    pub input: Option<u32>,
    pub coroutine: CoroutineId,
}

pub fn lock<T>(mu: &std::sync::Mutex<T>) -> wasmtime::Result<std::sync::MutexGuard<'_, T>> {
    mu.lock().map_err(|err| format_err!("{err}"))
}

impl starstream::std::cardano::Host for Ctx {
    fn block_height(&mut self) -> wasmtime::Result<i64> {
        Ok(self.cardano.block_height)
    }

    fn current_slot(&mut self) -> wasmtime::Result<i64> {
        Ok(self.cardano.current_slot)
    }
}

impl starstream::std::ledger::Host for Ctx {
    fn assert_transaction_signed_by(
        &mut self,
        key: starstream::std::ledger::PublicKey,
    ) -> wasmtime::Result<()> {
        self.required_signers.insert(key.dummy);
        Ok(())
    }
}

impl starstream_runtime::Host for Ctx {
    type UtxoContext = Arc<std::sync::Mutex<UtxoCtx>>;

    fn table(&mut self) -> &mut ResourceTable {
        &mut self.table
    }

    fn starstream(&mut self) -> &mut StarstreamCtx {
        &mut self.starstream
    }

    async fn call_utxo_main<'a>(
        mut store: StoreContextMut<'a, Self>,
        export: UtxoExport,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            UtxoContext<Self::UtxoContext>,
        ) -> Pin<
            Box<dyn Future<Output = wasmtime::Result<Utxo<Self::UtxoContext>>> + Send + 'b>,
        > + Send,
    ) -> wasmtime::Result<Utxo<Self::UtxoContext>> {
        let coroutine = store.data().next_coroutine;
        store.data_mut().next_coroutine.index = coroutine
            .index
            .checked_add(1)
            .context("too many coroutines")?;
        let cx = UtxoCtx {
            export,
            methods: HashSet::default(),
            input: None,
            coroutine,
        };
        let cx = UtxoContext::new(
            coroutine.seed,
            coroutine.index,
            Arc::new(std::sync::Mutex::new(cx)),
        );
        let utxo = f(&mut store, cx).await?;
        store.as_context_mut().data_mut().outputs.push(utxo.clone());
        Ok(utxo)
    }

    fn has_method(
        mut store: StoreContextMut<Self>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
        hash: (u64, u64, u64, u64),
    ) -> wasmtime::Result<bool> {
        let utxo = store.data_mut().table.get(&utxo)?;
        let cx = lock(utxo.context())?;
        Ok(cx.methods.contains(&hash))
    }

    fn drop_utxo(
        mut store: StoreContextMut<Self>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
    ) -> wasmtime::Result<()> {
        store.data_mut().table.delete(utxo)?;
        Ok(())
    }

    fn implements_method(
        mut store: StoreContextMut<Self>,
        cx: Resource<UtxoContext<Self::UtxoContext>>,
        hash: (u64, u64, u64, u64),
    ) -> wasmtime::Result<()> {
        let cx = store.data_mut().table.get_mut(&cx)?;
        let mut cx = lock(cx)?;
        cx.methods.insert(hash);
        Ok(())
    }

    fn resume(
        mut store: StoreContextMut<Self>,
        cx: Resource<UtxoContext<Self::UtxoContext>>,
    ) -> wasmtime::Result<()> {
        let cx = store.data_mut().table.get_mut(&cx)?;
        let mut cx = lock(cx)?;
        cx.methods.clear();
        Ok(())
    }

    fn drop_utxo_context(
        mut store: StoreContextMut<Self>,
        cx: Resource<UtxoContext<Self::UtxoContext>>,
    ) -> wasmtime::Result<()> {
        // TODO: raise `TokenReleased` for each token attached to the ending UTXO,
        // failing the transaction if the script does not handle it.
        store.data_mut().table.delete(cx)?;
        Ok(())
    }

    fn drop_token(
        mut store: StoreContextMut<Self>,
        token: Resource<Token>,
    ) -> wasmtime::Result<()> {
        store.data_mut().table.delete(token)?;
        Ok(())
    }

    async fn mint_token<'a>(
        mut store: StoreContextMut<'a, Self>,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
        )
            -> Pin<Box<dyn Future<Output = wasmtime::Result<Token>> + Send + 'b>>
        + Send,
    ) -> wasmtime::Result<Token> {
        let index = store.data().next_token;
        store.data_mut().next_token = index.checked_add(1).context("too many tokens")?;
        let token = f(&mut store).await?;
        store
            .data_mut()
            .tokens
            .push((TokenOrigin::Minted(index), token.clone()));
        Ok(token)
    }

    async fn burn_token<'a>(
        mut store: StoreContextMut<'a, Self>,
        token: Resource<Token>,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            Resource<Token>,
        )
            -> Pin<Box<dyn Future<Output = wasmtime::Result<()>> + Send + 'b>>
        + Send,
    ) -> wasmtime::Result<()> {
        let resource = store.data_mut().table.get(&token)?;
        let resource = resource.resource();
        f(&mut store, token).await?;
        let cx = store.data_mut();
        if let Some(TokenOrigin::Carried(id)) = cx.take_token(resource) {
            cx.burned_tokens.push(id);
        }
        Ok(())
    }

    async fn detach_token<'a>(
        mut store: StoreContextMut<'a, Self>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
        external_id: &Arc<str>,
        instance_name: &Arc<str>,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            Resource<Utxo<Self::UtxoContext>>,
        ) -> Pin<
            Box<dyn Future<Output = wasmtime::Result<Option<Resource<Token>>>> + Send + 'b>,
        > + Send,
    ) -> wasmtime::Result<Option<Resource<Token>>> {
        let Ctx {
            table,
            stored_tokens,
            ..
        } = store.data_mut();
        let holder = table.get(&utxo)?.clone();
        let attached = holder.tokens()?.iter().any(|token| {
            token.external_id() == external_id && token.instance_name() == instance_name
        });
        let input = {
            let cx = lock(holder.context())?;
            cx.input
        };
        let contract = parse_digest(external_id)?;
        if !attached
            && let Some(stored_tokens) = input.and_then(|input| stored_tokens.get_mut(&input))
            && let Some(index) = stored_tokens.iter().rposition(|StoredToken { token, .. }| {
                token.contract == contract && *token.instance == **instance_name
            })
        {
            let stored = stored_tokens.remove(index);
            let origin = stored.token.origin.clone();
            let context = format!(
                "failed to load attached `{instance_name}` token of contract `{external_id}`"
            );
            let token = stored.load(&mut store).await.context(context)?;
            store.data_mut().tokens.push((origin, token.clone()));
            holder.push_token(token)?;
        }
        f(&mut store, utxo).await
    }

    fn emit_event(
        mut store: StoreContextMut<Self>,
        abi_name: &Arc<str>,
        name: &Arc<str>,
        ty: types::ComponentFunc,
        params: &[Val],
    ) -> wasmtime::Result<()> {
        let mut buf = BytesMut::new();
        for (v, (.., ty)) in zip(params, ty.params()) {
            ValEncoder::new(ty)
                .encode(v, &mut buf)
                .context("failed to encode event parameter")?;
        }
        let Ctx { events, .. } = store.data_mut();
        events.push(TransactionEvent {
            abi_name: abi_name.as_ref().into(),
            name: name.as_ref().into(),
            params: buf.to_vec().into(),
        });
        Ok(())
    }
}
