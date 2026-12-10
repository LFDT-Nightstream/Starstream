use core::iter::zip;
use core::pin::Pin;

use std::collections::{HashMap, HashSet};
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

use clap::Args;
use sha2::{Digest as _, Sha256};
use starstream_runtime::{
    Contract, ContractLookup, Host, ScriptValueType, StarstreamCtx, Token, Utxo, UtxoContext,
    UtxoExport, bindings,
};
use starstream_types::encode_digest;
use tracing::{debug, info, instrument};
use wasmtime::component::{Component, Resource, ResourceTable, Val, types};
use wasmtime::error::Context as _;
use wasmtime::{Store, StoreContextMut, bail, ensure};

/// Fuel of a coordination script call on WASI, where nothing can interrupt it.
#[cfg(target_os = "wasi")]
const FUEL: u64 = 1_000_000_000;

/// Run a coordination script exported by a Wasm component
#[derive(Args, Debug)]
pub struct Run {
    /// Path to Wasm component
    wasm: PathBuf,

    /// Script to run
    script: String,

    /// Script arguments
    args: Vec<String>,

    /// Contracts to import
    #[arg(long = "import", value_name = "PATH")]
    imports: Vec<PathBuf>,
}

#[derive(Default)]
pub(crate) struct Ctx {
    table: ResourceTable,
    starstream: StarstreamCtx,
    outputs: Vec<Utxo<Arc<Mutex<UtxoCtx>>>>,
    coroutines: u32,
}

#[derive(Debug, Default)]
pub(crate) struct UtxoCtx {
    methods: HashSet<(u64, u64, u64, u64)>,
}

#[derive(Default)]
struct Imports(HashMap<String, Contract<Ctx>>);

impl ContractLookup<Ctx> for &Imports {
    fn get_contract(&self, external_id: &str) -> wasmtime::Result<Contract<Ctx>> {
        let contract = self
            .0
            .get(external_id)
            .with_context(|| format!("contract `{external_id}` not found"))?;
        Ok(contract.clone())
    }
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

    #[instrument(level = "trace", skip_all, ret)]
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
        let Ctx { outputs, .. } = store.data_mut();
        info!(i = outputs.len(), "constructed UTXO");
        store.data_mut().outputs.push(utxo.clone());
        Ok(utxo)
    }

    #[instrument(level = "debug", skip(store, utxo), ret)]
    fn has_method(
        mut store: StoreContextMut<Self>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
        hash: (u64, u64, u64, u64),
    ) -> wasmtime::Result<bool> {
        let utxo = store.data_mut().table.get(&utxo)?;
        Ok(utxo.context().lock().unwrap().methods.contains(&hash))
    }

    #[instrument(level = "debug", skip_all, ret)]
    fn drop_utxo(
        mut store: StoreContextMut<Self>,
        utxo: Resource<Utxo<Self::UtxoContext>>,
    ) -> wasmtime::Result<()> {
        store.data_mut().table.delete(utxo)?;
        Ok(())
    }

    #[instrument(level = "debug", skip(store, cx), ret)]
    fn implements_method(
        mut store: StoreContextMut<Self>,
        cx: Resource<UtxoContext<Self::UtxoContext>>,
        hash: (u64, u64, u64, u64),
    ) -> wasmtime::Result<()> {
        let cx = store.data_mut().table.get_mut(&cx)?;
        cx.lock().unwrap().methods.insert(hash);
        Ok(())
    }

    #[instrument(level = "debug", skip_all, ret)]
    fn resume(
        mut store: StoreContextMut<Self>,
        cx: Resource<UtxoContext<Self::UtxoContext>>,
    ) -> wasmtime::Result<()> {
        let cx = store.data_mut().table.get_mut(&cx)?;
        cx.lock().unwrap().methods.clear();
        Ok(())
    }

    #[instrument(level = "debug", skip_all, ret)]
    fn drop_utxo_context(
        mut store: StoreContextMut<Self>,
        cx: Resource<UtxoContext<Self::UtxoContext>>,
    ) -> wasmtime::Result<()> {
        store.data_mut().table.delete(cx)?;
        Ok(())
    }

    #[instrument(level = "debug", skip_all, ret)]
    fn drop_token(
        mut store: StoreContextMut<Self>,
        token: Resource<Token>,
    ) -> wasmtime::Result<()> {
        store.data_mut().table.delete(token)?;
        Ok(())
    }

    #[instrument(level = "debug", skip(_store, _ty), ret)]
    fn emit_event(
        _store: StoreContextMut<Self>,
        abi_name: &Arc<str>,
        name: &Arc<str>,
        _ty: types::ComponentFunc,
        params: &[Val],
    ) -> wasmtime::Result<()> {
        let params = Val::Tuple(params.to_vec())
            .to_wave()
            .context("failed to encode parameters")?;
        info!(abi = ?abi_name, event = ?name, params);
        Ok(())
    }
}

pub fn load(
    wasm: &Path,
    imports: &mut dyn Iterator<Item = &Path>,
) -> wasmtime::Result<(wasmtime::Engine, Contract<Ctx>)> {
    let mut engine_config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut engine_config);
    #[cfg(target_os = "wasi")]
    starstream_runtime_web::configure_wasmtime(&mut engine_config)?;
    #[cfg(target_os = "wasi")]
    engine_config.consume_fuel(true);
    let engine = wasmtime::Engine::new(&engine_config)?;

    let mut lookup = Imports::default();
    for import in imports {
        let wasm = fs::read(import)
            .with_context(|| format!("failed to read import contract `{}`", import.display()))?;
        let component =
            Component::new(&engine, &wasm).context("failed to compile import contract")?;
        let digest = encode_digest(&Sha256::digest(&wasm).into());
        let contract = Contract::new(&component, &digest, &lookup)
            .with_context(|| format!("failed to load import contract `{}`", import.display()))?;
        debug!(?digest, path = %import.display(), "imported contract");
        lookup.0.insert(digest, contract);
    }

    let wasm = fs::read(wasm).context("failed to read contract")?;
    let component = Component::new(&engine, &wasm).context("failed to compile contract")?;
    let digest = encode_digest(&Sha256::digest(&wasm).into());
    let contract =
        Contract::new(&component, &digest, &lookup).context("failed to load contract")?;
    Ok((engine, contract))
}

pub async fn call(
    engine: &wasmtime::Engine,
    contract: &Contract<Ctx>,
    script: &str,
    args: &mut dyn ExactSizeIterator<Item = &str>,
) -> wasmtime::Result<String> {
    let mut store = Store::new(engine, Ctx::default());
    #[cfg(target_os = "wasi")]
    store.set_fuel(FUEL)?;
    let script = contract.get_coordination_script(script)?;
    ensure!(
        !script.params().iter().any(ScriptValueType::has_handles),
        "parameters with UTXOs or tokens are not supported"
    );
    ensure!(
        script
            .results()
            .iter()
            .all(|ty| *ty == ScriptValueType::Utxo || !ty.has_handles()),
        "token results and results with nested UTXOs or tokens are not supported"
    );
    let contract = contract.instantiate(&mut store).await?;
    let params_ty = script.ty().params();
    ensure!(
        params_ty.len() == args.len(),
        "expected {} arguments, got {}",
        params_ty.len(),
        args.len(),
    );
    let params = zip(params_ty, args)
        .map(|((name, ty), arg)| {
            Val::from_wave(&ty, arg).with_context(|| format!("failed to parse argument `{name}`"))
        })
        .collect::<wasmtime::Result<Vec<_>>>()?;
    let mut results = vec![Val::Bool(false); script.ty().results().len()];
    contract
        .call_coordination_script(&mut store, &script, &params, &mut results)
        .await?;
    debug!(outputs = store.data().outputs.len(), "script returned");
    'outer: for (result, ty) in zip(&mut results, script.results()) {
        if *ty == ScriptValueType::Utxo {
            let Val::Resource(utxo) = *result else {
                bail!("UTXO result is not a resource")
            };
            let utxo = utxo
                .try_into_resource(&mut store)
                .context("result resource is not a UTXO")?;
            let utxo: &Utxo<Arc<Mutex<UtxoCtx>>> = store
                .data()
                .table
                .get(&utxo)
                .context("result UTXO not found")?;
            for (i, out) in zip(0.., &store.data().outputs) {
                if utxo.resource() == out.resource() {
                    *result = Val::U32(i);
                    continue 'outer;
                }
            }
            bail!("failed to identify result resource");
        }
    }
    let results = Val::Tuple(results)
        .to_wave()
        .context("failed to encode results")?;
    Ok(results)
}

async fn exec(
    Run {
        wasm,
        script,
        args,
        imports,
    }: Run,
) -> wasmtime::Result<()> {
    let (engine, contract) = load(&wasm, &mut imports.iter().map(|p| p.as_path()))?;
    let results = call(
        &engine,
        &contract,
        &script,
        &mut args.iter().map(|a| a.as_str()),
    )
    .await?;
    println!("{results}");
    Ok(())
}

impl Run {
    pub async fn exec(self) -> miette::Result<()> {
        exec(self).await.map_err(crate::wasmtime_error_to_report)
    }
}
