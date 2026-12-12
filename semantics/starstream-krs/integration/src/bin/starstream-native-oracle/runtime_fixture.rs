//! Host state and observations for the native component oracle.
//!
//! This fixture started from the runtime test harness at Starstream 87d5d7ad.
//! The oracle owns its scripted Cardano replies and resource observations here.

use std::collections::BTreeMap;
use std::pin::Pin;
use std::sync::{Arc, LazyLock, Mutex, Weak};

use serde_json::Value;
use sha2::{Digest as _, Sha256};
use starstream_runtime::{Host, StarstreamCtx, Token, Utxo, UtxoContext, UtxoExport, bindings};
use tracing::instrument;
use wasmtime::component::{Resource, ResourceAny, ResourceTable, Val, types};
use wasmtime::error::Context as _;
use wasmtime::{StoreContextMut, Trap, ensure};

pub static ENGINE: LazyLock<wasmtime::Engine> = LazyLock::new(|| {
    let mut engine_config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut engine_config);
    wasmtime::Engine::new(&engine_config).expect("failed to construct engine")
});

pub fn method_hash(name: &str) -> (u64, u64, u64, u64) {
    let digest = Sha256::digest(name.as_bytes());
    let (chunks, remainder) = digest.as_chunks::<8>();
    assert!(remainder.is_empty());
    let [a, b, c, d] = *chunks else {
        unreachable!("SHA-256 produces 32 bytes")
    };
    (
        u64::from_le_bytes(a),
        u64::from_le_bytes(b),
        u64::from_le_bytes(c),
        u64::from_le_bytes(d),
    )
}

#[derive(Debug, Eq, PartialEq)]
pub struct Event {
    pub abi_name: Arc<str>,
    pub name: Arc<str>,
    pub params: Box<[Val]>,
}

#[derive(Debug, Default)]
pub struct Ctx {
    pub table: ResourceTable,
    pub starstream: StarstreamCtx,
    pub events: Vec<Event>,
    pub outputs: Vec<Utxo<Arc<Mutex<UtxoCtx>>>>,
    pub cardano_fixture: Option<CardanoFixture>,
    pub resources: ResourceObservations,
    pub coroutines: u32,
}

/// Ordered context reads used by the component execution oracle.
#[derive(Debug, Default)]
pub struct CardanoFixture {
    pub replies: std::collections::VecDeque<CardanoReply>,
    pub consumed: Vec<CardanoReply>,
    pub calls: Vec<&'static str>,
}

#[derive(Debug, serde::Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
pub enum CardanoReply {
    Result { id: usize, value: i64 },
    Failed { id: usize, reason: String },
}

#[derive(Debug)]
struct HostFailure(String);

impl std::fmt::Display for HostFailure {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}
impl std::error::Error for HostFailure {}

pub fn cardano_fixture(inputs: &Value) -> wasmtime::Result<Option<CardanoFixture>> {
    let Some(entries) = inputs["host_replies"].as_array() else {
        return Ok(None);
    };
    let mut fixture = CardanoFixture::default();
    for (index, entry) in entries.iter().enumerate() {
        let reply: CardanoReply =
            serde_json::from_value(entry.clone()).context("invalid Cardano response")?;
        let (CardanoReply::Result { id, .. } | CardanoReply::Failed { id, .. }) = reply;
        ensure!(
            id == index,
            "fixture response IDs must follow request order"
        );
        fixture.replies.push_back(reply);
    }
    Ok(Some(fixture))
}

impl CardanoFixture {
    pub fn append_observations(&mut self, observations: &mut Vec<String>) {
        observations.extend(
            self.calls
                .drain(..)
                .map(|name| format!("host:starstream:std/cardano:{name}")),
        );
    }

    fn read(&mut self, function: &'static str) -> wasmtime::Result<i64> {
        self.calls.push(function);
        let reply = self
            .replies
            .pop_front()
            .ok_or_else(|| wasmtime::format_err!("no fixture response for {function}"))?;
        let result = match &reply {
            CardanoReply::Result { value, .. } => Ok(*value),
            CardanoReply::Failed { reason, .. } => {
                Err(wasmtime::Error::new(HostFailure(reason.clone())))
            }
        };
        self.consumed.push(reply);
        result
    }
}

/// Run-local identities for independently observable resource transitions.
#[derive(Debug, Default)]
pub struct ResourceObservations {
    utxos: Vec<Weak<Mutex<UtxoCtx>>>,
    tokens: Vec<ResourceAny>,
    pub token_operations: Vec<String>,
    pub token_holders: BTreeMap<usize, usize>,
}

impl ResourceObservations {
    pub fn utxo_id(&mut self, context: &Arc<Mutex<UtxoCtx>>) -> usize {
        let identity = Arc::downgrade(context);
        if let Some(index) = self.utxos.iter().position(|utxo| utxo.ptr_eq(&identity)) {
            return index;
        }
        let index = self.utxos.len();
        self.utxos.push(identity);
        index
    }

    fn token_id(&mut self, token: ResourceAny) -> usize {
        if let Some(index) = self.tokens.iter().position(|existing| *existing == token) {
            return index;
        }
        let index = self.tokens.len();
        self.tokens.push(token);
        index
    }

    pub fn record_mint(&mut self, token: &Token) {
        let index = self.token_id(token.resource());
        self.token_operations
            .push(format!("mint:{index}:{}", token.instance_name()));
    }

    pub fn record_burn(&mut self, token: ResourceAny) {
        let index = self.token_id(token);
        self.token_operations.push(format!("burn:{index}"));
        self.token_holders.remove(&index);
    }

    fn record_attachment(
        &mut self,
        attach: bool,
        token: ResourceAny,
        context: &Arc<Mutex<UtxoCtx>>,
    ) {
        let index = self.token_id(token);
        let holder = self.utxo_id(context);
        if attach {
            self.token_operations
                .push(format!("attach:{index}:{holder}"));
            self.token_holders.insert(index, holder);
        } else {
            self.token_operations
                .push(format!("detach:{index}:{holder}"));
            self.token_holders.remove(&index);
        }
    }
}

#[derive(Debug, Default)]
pub struct UtxoCtx {
    pub methods: Vec<(u64, u64, u64, u64)>,
    pub dropped: bool,
}

impl bindings::starstream::std::cardano::Host for Ctx {
    fn block_height(&mut self) -> wasmtime::Result<i64> {
        match &mut self.cardano_fixture {
            Some(fixture) => fixture.read("block-height"),
            None => Ok(0),
        }
    }

    fn current_slot(&mut self) -> wasmtime::Result<i64> {
        match &mut self.cardano_fixture {
            Some(fixture) => fixture.read("current-slot"),
            None => Ok(0),
        }
    }
}

impl bindings::starstream::std::ledger::Host for Ctx {
    fn assert_transaction_signed_by(
        &mut self,
        _key: bindings::starstream::std::ledger::PublicKey,
    ) -> wasmtime::Result<()> {
        // TODO: real implementation.
        Ok(())
    }
}

impl Host for Ctx {
    type UtxoContext = Arc<Mutex<UtxoCtx>>;

    fn table(&mut self) -> &mut ResourceTable {
        &mut self.table
    }

    fn starstream(&mut self) -> &mut StarstreamCtx {
        &mut self.starstream
    }

    async fn call_utxo_main<'a>(
        mut store: StoreContextMut<'a, Self>,
        _export: UtxoExport,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            UtxoContext<Self::UtxoContext>,
        ) -> Pin<
            Box<dyn Future<Output = wasmtime::Result<Utxo<Self::UtxoContext>>> + Send + 'b>,
        > + Send,
    ) -> wasmtime::Result<Utxo<Self::UtxoContext>> {
        let coroutine = store.data().coroutines;
        store.data_mut().coroutines = coroutine.checked_add(1).context("too many coroutines")?;
        let cx = Self::UtxoContext::default();
        store.data_mut().resources.utxo_id(&cx);
        let utxo = f(
            &mut store,
            UtxoContext::new([0; 32], coroutine, Arc::clone(&cx)),
        )
        .await?;
        store.data_mut().outputs.push(utxo.clone());
        Ok(utxo)
    }

    #[instrument(skip(store, utxo), ret)]
    fn has_method(
        mut store: StoreContextMut<Self>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
        hash: (u64, u64, u64, u64),
    ) -> wasmtime::Result<bool> {
        let utxo = store.data_mut().table.get(&utxo)?;
        Ok(utxo.context().lock().unwrap().methods.contains(&hash))
    }

    #[instrument(skip(store, utxo), ret)]
    fn drop_utxo(
        mut store: StoreContextMut<Self>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
    ) -> wasmtime::Result<()> {
        store.data_mut().table.delete(utxo)?;
        Ok(())
    }

    #[instrument(skip(store, cx), ret)]
    fn implements_method(
        mut store: StoreContextMut<Self>,
        cx: Resource<UtxoContext<Self::UtxoContext>>,
        hash: (u64, u64, u64, u64),
    ) -> wasmtime::Result<()> {
        let cx = store.data_mut().table.get_mut(&cx)?;
        cx.lock().unwrap().methods.push(hash);
        Ok(())
    }

    #[instrument(skip(store, cx), ret)]
    fn resume(
        mut store: StoreContextMut<Self>,
        cx: Resource<UtxoContext<Self::UtxoContext>>,
    ) -> wasmtime::Result<()> {
        let cx = store.data_mut().table.get_mut(&cx)?;
        cx.lock().unwrap().methods.clear();
        Ok(())
    }

    #[instrument(skip(store, cx), ret)]
    fn drop_utxo_context(
        mut store: StoreContextMut<Self>,
        cx: Resource<UtxoContext<Self::UtxoContext>>,
    ) -> wasmtime::Result<()> {
        let cx = store.data_mut().table.delete(cx)?;
        cx.lock().unwrap().dropped = true;
        Ok(())
    }

    #[instrument(skip(store, token), ret)]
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
        let token = f(&mut store).await?;
        store.data_mut().resources.record_mint(&token);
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
        let identity = store.data_mut().table.get(&token)?.resource();
        f(&mut store, token).await?;
        store.data_mut().resources.record_burn(identity);
        Ok(())
    }

    async fn attach_token<'a>(
        store: StoreContextMut<'a, Self>,
        token: Resource<Token>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            Resource<Token>,
            Resource<Utxo<Self::UtxoContext>>,
        )
            -> Pin<Box<dyn Future<Output = wasmtime::Result<()>> + Send + 'b>>
        + Send,
    ) -> wasmtime::Result<()> {
        observe_attachment(store, token, utxo, true, f).await
    }

    async fn detach_token<'a>(
        store: StoreContextMut<'a, Self>,
        token: Resource<Token>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
        f: impl for<'b> FnOnce(
            &'b mut StoreContextMut<'a, Self>,
            Resource<Token>,
            Resource<Utxo<Self::UtxoContext>>,
        )
            -> Pin<Box<dyn Future<Output = wasmtime::Result<()>> + Send + 'b>>
        + Send,
    ) -> wasmtime::Result<()> {
        observe_attachment(store, token, utxo, false, f).await
    }

    #[instrument(skip(store, _ty), ret)]
    fn emit_event(
        mut store: StoreContextMut<Self>,
        abi_name: &Arc<str>,
        name: &Arc<str>,
        _ty: types::ComponentFunc,
        params: &[Val],
    ) -> wasmtime::Result<()> {
        let Ctx { events, .. } = store.data_mut();
        events.push(Event {
            abi_name: Arc::clone(abi_name),
            name: Arc::clone(name),
            params: params.into(),
        });
        Ok(())
    }
}

async fn observe_attachment<'a>(
    mut store: StoreContextMut<'a, Ctx>,
    token: Resource<Token>,
    utxo: Resource<Utxo<Arc<Mutex<UtxoCtx>>>>,
    attach: bool,
    f: impl for<'b> FnOnce(
        &'b mut StoreContextMut<'a, Ctx>,
        Resource<Token>,
        Resource<Utxo<Arc<Mutex<UtxoCtx>>>>,
    ) -> Pin<Box<dyn Future<Output = wasmtime::Result<()>> + Send + 'b>>
    + Send,
) -> wasmtime::Result<()> {
    let table = &store.data_mut().table;
    let token_identity = table.get(&token)?.resource();
    let context = Arc::clone(table.get(&utxo)?.context());
    f(&mut store, token, utxo).await?;
    store
        .data_mut()
        .resources
        .record_attachment(attach, token_identity, &context);
    Ok(())
}

pub fn scalar_result_reading(value: &Val) -> Option<String> {
    Some(match value {
        Val::S8(value) => format!("i8:{value}"),
        Val::S16(value) => format!("i16:{value}"),
        Val::S32(value) => format!("i32:{value}"),
        Val::S64(value) => format!("i64:{value}"),
        Val::U8(value) => format!("u8:{value}"),
        Val::U16(value) => format!("u16:{value}"),
        Val::U32(value) => format!("u32:{value}"),
        Val::U64(value) => format!("u64:{value}"),
        Val::Bool(value) => format!("bool:{value}"),
        _ => return None,
    })
}

pub fn scalar_argument(value: &Value, ty: types::Type) -> Option<Val> {
    use types::Type;
    match ty {
        Type::Bool => value.as_bool().map(Val::Bool),
        Type::S8 => value
            .as_i64()
            .and_then(|value| i8::try_from(value).ok())
            .map(Val::S8),
        Type::S16 => value
            .as_i64()
            .and_then(|value| i16::try_from(value).ok())
            .map(Val::S16),
        Type::S32 => value
            .as_i64()
            .and_then(|value| i32::try_from(value).ok())
            .map(Val::S32),
        Type::U8 => value
            .as_u64()
            .and_then(|value| u8::try_from(value).ok())
            .map(Val::U8),
        Type::U16 => value
            .as_u64()
            .and_then(|value| u16::try_from(value).ok())
            .map(Val::U16),
        Type::U32 => value
            .as_u64()
            .and_then(|value| u32::try_from(value).ok())
            .map(Val::U32),
        Type::S64 => value.as_i64().map(Val::S64),
        Type::U64 => value
            .as_u64()
            .or_else(|| value["$int"].as_str()?.parse().ok())
            .map(Val::U64),
        _ => None,
    }
}

pub fn language_trap_kind(error: &wasmtime::Error) -> Option<&'static str> {
    if error.downcast_ref::<HostFailure>().is_some() {
        return Some("host-failure");
    }
    match error.downcast_ref::<Trap>() {
        Some(Trap::UnreachableCodeReached) => Some("wasm-unreachable"),
        Some(Trap::IntegerOverflow | Trap::IntegerDivisionByZero) => Some("integer-trap"),
        _ => error.chain().find_map(|cause| {
            let message = cause.to_string();
            if message.starts_with("effect not handled:") {
                Some("unhandled-effect")
            } else if message.contains("UTXO has ended") {
                Some("unavailable-resource-method")
            } else {
                None
            }
        }),
    }
}
