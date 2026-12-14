use std::pin::Pin;
use std::sync::{Arc, LazyLock, Mutex};

use sha2::{Digest as _, Sha256};
use starstream_compiler::typecheck::TypecheckSuccess;
use starstream_compiler::{TypecheckFailure, TypecheckOptions, parse_program, typecheck_program};
use starstream_runtime::{
    Contract, ContractLookup, Host, StarstreamCtx, Token, Utxo, UtxoContext, UtxoExport, bindings,
};
use tracing::instrument;
use wasmtime::component::{Resource, ResourceTable, Val, types};
use wasmtime::error::Context as _;
use wasmtime::{StoreContextMut, bail, ensure, format_err};

pub static ENGINE: LazyLock<wasmtime::Engine> = LazyLock::new(|| {
    let mut engine_config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut engine_config);
    wasmtime::Engine::new(&engine_config).expect("failed to construct engine")
});

pub fn compile_contract(source: &str) -> wasmtime::Result<Vec<u8>> {
    let (program, errs) = parse_program(source).into_output_errors();
    ensure!(errs.is_empty(), "failed to parse program: {errs:?}");
    let program = program.context("parser did not produce a program")?;

    let TypecheckSuccess { program, .. } = typecheck_program(&program, TypecheckOptions::default())
        .map_err(|TypecheckFailure { errors, .. }| {
            format_err!("failed to typecheck program: {:?}", errors)
        })?;

    let compile_result = starstream_to_wasm::compile(&program);
    ensure!(
        compile_result.errors.is_empty(),
        "failed to compile program: {:#?}",
        compile_result.errors
    );

    Ok(compile_result.to_component().unwrap().to_vec())
}

pub fn method_hash(name: &str) -> (u64, u64, u64, u64) {
    let digest = Sha256::digest(name.as_bytes());
    let mut chunks = digest
        .as_chunks::<8>()
        .0
        .iter()
        .map(|chunk| u64::from_le_bytes(*chunk));
    let hash = (
        chunks.next().unwrap(),
        chunks.next().unwrap(),
        chunks.next().unwrap(),
        chunks.next().unwrap(),
    );
    assert_eq!(chunks.next(), None);
    hash
}

pub struct NoopContractLookup;

impl<T> ContractLookup<T> for NoopContractLookup {
    fn get_contract(&self, external_id: &str) -> wasmtime::Result<Contract<T>> {
        bail!("contract with external_id `{external_id}` unknown")
    }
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
    pub coroutines: u32,
}

#[derive(Debug, Default)]
pub struct UtxoCtx {
    pub methods: Vec<(u64, u64, u64, u64)>,
    pub dropped: bool,
}

impl bindings::starstream::std::cardano::Host for Ctx {
    fn block_height(&mut self) -> wasmtime::Result<i64> {
        Ok(0)
    }

    fn current_slot(&mut self) -> wasmtime::Result<i64> {
        Ok(0)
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
        let next = coroutine.checked_add(1).context("too many coroutines")?;
        store.data_mut().coroutines = next;
        let cx = Self::UtxoContext::default();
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
