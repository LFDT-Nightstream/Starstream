use std::sync::{Arc, Mutex};

use serde_json::{Value, json};
use starstream_runtime::{Contract, MethodExport, StorageExport, Utxo, UtxoExport};
use wasmtime::component::{Component, Resource, Val};
use wasmtime::error::Context as _;
use wasmtime::{Store, bail, ensure};

use super::runtime_common::{Ctx, ENGINE, NoopContractLookup, UtxoCtx, compile_contract};

pub(super) type Score = Utxo<Arc<Mutex<UtxoCtx>>>;

pub(super) fn state(fields: &[(String, Val)]) -> wasmtime::Result<Value> {
    let [
        (y, Val::S32(point)),
        (c, Val::S64(chips)),
        (m, Val::S64(mult)),
        (yi, Val::S32(yield1)),
        (yv, Val::S32(yield1_v1)),
    ] = fields
    else {
        bail!("unexpected score storage {fields:?}")
    };
    ensure!(
        [y, c, m, yi, yv].map(String::as_str) == ["yield", "chips", "mult", "yield1", "yield1-v1"]
    );
    ensure!((*yield1, *yield1_v1) == (1, 2));
    Ok(json!({ "point": point, "storage": { "chips": *chips as u64, "mult": *mult as u64 } }))
}

async fn getter(
    store: &mut Store<Ctx>,
    utxo: &Score,
    method: &MethodExport,
    storage: &StorageExport,
) -> wasmtime::Result<Value> {
    let mut results = [Val::Bool(false)];
    utxo.call_method(
        &mut *store,
        method,
        [Val::Resource(utxo.resource())],
        &mut results,
    )
    .await?;
    let [Val::U64(value)] = results else {
        bail!("expected a U64 getter result")
    };
    let after = utxo.storage(storage).call_get(&mut *store).await?;
    Ok(
        json!({ "result": {"ty":"U64","value":value}, "state":state(&after)?, "events":store.data().events.len() }),
    )
}

pub(super) struct Session {
    pub store: Store<Ctx>,
    pub utxo: Score,
    pub context: Arc<Mutex<UtxoCtx>>,
    context_rep: u32,
}

impl Session {
    pub async fn open(
        contract: &Contract<Ctx>,
        export: &UtxoExport,
        saved: Option<(&StorageExport, Vec<(String, Val)>)>,
    ) -> wasmtime::Result<Self> {
        let mut store = Store::<Ctx>::new(&ENGINE, Ctx::default());
        let instance = contract.instantiate(&mut store).await?;
        let context = Arc::new(Mutex::new(UtxoCtx::default()));
        let resource = store.data_mut().table.push(context.clone())?;
        let context_rep = resource.rep();
        let resource = resource.try_into_resource_any(&mut store)?;
        let utxo = if let Some((storage, fields)) = saved {
            instance
                .load_utxo(
                    &mut store,
                    export,
                    storage,
                    context.clone(),
                    [Val::Resource(resource), Val::Record(fields)],
                )
                .await?
        } else {
            let new = contract.get_utxo_main(export, "[static]utxo.new")?;
            instance
                .call_utxo_main(
                    &mut store,
                    export,
                    &new,
                    context.clone(),
                    [Val::Resource(resource)],
                )
                .await?
        };
        Ok(Self {
            store,
            utxo,
            context,
            context_rep,
        })
    }

    pub async fn release(mut self) -> wasmtime::Result<()> {
        self.utxo.drop(&mut self.store).await?;
        let Ctx {
            mut table,
            starstream,
            outputs,
            ..
        } = self.store.into_data();
        if !self.context.lock().unwrap().dropped {
            table.delete(Resource::<Arc<Mutex<UtxoCtx>>>::new_own(self.context_rep))?;
        }
        ensure!(outputs.is_empty());
        ensure!(table.is_empty());
        ensure!(starstream.instance_stack.is_empty());
        ensure!(starstream.effect_stack.is_empty());
        Ok(())
    }
}

pub async fn observe(source: &str) -> wasmtime::Result<Value> {
    let wasm = compile_contract(source)?;
    let component = Component::from_binary(&ENGINE, &wasm)?;
    let contract = Contract::<Ctx>::new(&component, None, NoopContractLookup)?;
    let export = contract.get_utxo("score-progress")?;
    let storage = export
        .storage()
        .context("missing score storage interface")?;
    let get_chips = contract.get_utxo_method(&export, "[method]utxo.get-chips")?;

    let mut live = Session::open(&contract, &export, None).await?;
    let saved = live.utxo.storage(storage).call_get(&mut live.store).await?;
    let context_view = live.context.lock().unwrap();
    ensure!(!context_view.dropped);
    let methods: Vec<_> = context_view
        .methods
        .iter()
        .map(|(a, b, c, d)| [a, b, c, d].map(|word| word.to_string()))
        .collect();
    drop(context_view);
    let constructed = json!({ "state": state(&saved)?, "methods": methods, "events": live.store.data().events.len() });
    let live_result = getter(&mut live.store, &live.utxo, &get_chips, storage).await?;

    let mut fresh = Session::open(&contract, &export, Some((storage, saved))).await?;
    let fresh_result = getter(&mut fresh.store, &fresh.utxo, &get_chips, storage).await?;
    {
        let fresh_view = fresh.context.lock().unwrap();
        ensure!(fresh_view.methods.is_empty());
        ensure!(!fresh_view.dropped);
    }
    live.release().await?;
    fresh.release().await?;

    Ok(json!({ "constructor":constructed, "live":live_result, "fresh":fresh_result }))
}
