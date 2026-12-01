//! Compare each live UTXO call with a call restored from its pre-call storage.

use super::*;
use starstream_runtime::{MethodExport, StorageExport};
use wasmtime::component::Resource;

type NativeUtxo = Utxo<Arc<Mutex<UtxoCtx>>>;

struct ReplayTarget<'a> {
    contract: &'a Contract<Ctx>,
    export: UtxoExport,
    storage: StorageExport,
}

pub(super) async fn run(
    contract: &Contract<Ctx>,
    constructor: &str,
    calls: &[Value],
    external_contracts: usize,
) -> wasmtime::Result<Value> {
    let mut exports = contract.utxos();
    let (_, export) = exports.next().context("method replay requires a UTXO")?;
    ensure!(
        exports.next().is_none(),
        "method replay requires one UTXO export"
    );
    let export = export?;
    let storage = export
        .storage()
        .context("method replay requires storage")?
        .clone();
    let constructor = contract.get_utxo_main(
        &export,
        &format!("[static]utxo.{}", to_kebab_case(constructor)),
    )?;
    let target = ReplayTarget {
        contract,
        export,
        storage,
    };

    let mut store = Store::new(&ENGINE, Ctx::default());
    let context = Arc::new(Mutex::new(UtxoCtx::default()));
    let resource = store.data_mut().table.push(Arc::clone(&context))?;
    let resource = resource.try_into_resource_any(&mut store)?;
    let instance = contract.instantiate(&mut store).await?;
    let utxo = instance
        .call_utxo_main(
            &mut store,
            &target.export,
            &constructor,
            Arc::clone(&context),
            [Val::Resource(resource)],
        )
        .await?;

    ensure!(
        store.data().events.is_empty(),
        "constructor emitted events before replay"
    );
    let mut trace = inspect_utxo(&target.export, &mut store, &utxo).await?;
    for call in calls {
        let (call, params) = if let Some(call) = call.get("ReplayWithArgument") {
            let argument = call["argument"]
                .as_u64()
                .context("expected a u64 method argument")?;
            (call, vec![Val::U64(argument)])
        } else {
            (
                call.get("ReplayWithoutArgument")
                    .context("expected a UTXO method call")?,
                Vec::new(),
            )
        };
        let name = call["method"].as_str().context("expected a method name")?;
        let name = to_kebab_case(name);
        let method = contract.get_utxo_method(&target.export, &format!("[method]utxo.{name}"))?;
        let before = utxo.storage(&target.storage).call_get(&mut store).await?;
        let before_dropped = context.lock().unwrap().dropped;
        let events_before = store.data().events.len();
        let results = invoke(&mut store, &utxo, &method, &params).await?;
        let after = utxo.storage(&target.storage).call_get(&mut store).await?;
        let dropped = context.lock().unwrap().dropped;
        let expected_drop = !before_dropped && dropped;

        let replay = target
            .invoke_from_snapshot(before, &method, &params, expected_drop)
            .await?;
        ensure!(
            replay.storage == after,
            "reloaded {name} produced different storage"
        );
        ensure!(
            replay.results == results,
            "reloaded {name} returned different values"
        );
        ensure!(
            replay.events == store.data().events[events_before..],
            "reloaded {name} emitted different events"
        );

        trace.push(format!("call:{name}"));
        trace.push(match results.as_slice() {
            [] => "result:unit".to_owned(),
            [Val::U64(result)] => format!("result:u64:{result}"),
            _ => bail!("unsupported UTXO replay result {results:?}"),
        });
        trace.extend(inspect_utxo(&target.export, &mut store, &utxo).await?);
    }
    let state = utxo_state(&target.export, &mut store, &utxo).await?;
    utxo.drop(&mut store).await?;
    ensure!(store.data().outputs.is_empty(), "replay produced UTXOs");
    ensure_runtime_cleanup(store.data())?;
    let context = Arc::into_inner(context)
        .context("live UTXO context still has owners")?
        .into_inner()
        .unwrap();
    ensure!(
        context.dropped && context.methods.is_empty(),
        "live UTXO context was not cleared"
    );
    let observations = RuntimeObservations {
        utxo_details: trace,
        ..RuntimeObservations::capture(store.data())?
    };
    completed(
        contract,
        state.lifecycle,
        0,
        storage_map(state.storage),
        state.active_methods,
        external_contracts,
        &observations,
    )
}

struct ReplayResult {
    storage: Vec<(String, Val)>,
    results: Vec<Val>,
    events: Vec<common::Event>,
}

impl ReplayTarget<'_> {
    async fn invoke_from_snapshot(
        &self,
        storage: Vec<(String, Val)>,
        method: &MethodExport,
        params: &[Val],
        expected_drop: bool,
    ) -> wasmtime::Result<ReplayResult> {
        let mut store = Store::new(&ENGINE, Ctx::default());
        let context = Arc::new(Mutex::new(UtxoCtx::default()));
        let resource = store.data_mut().table.push(Arc::clone(&context))?;
        let rep = resource.rep();
        let resource = resource.try_into_resource_any(&mut store)?;
        let instance = self.contract.instantiate(&mut store).await?;
        let utxo = instance
            .load_utxo(
                &mut store,
                &self.export,
                &self.storage,
                Arc::clone(&context),
                [Val::Resource(resource), Val::Record(storage)],
            )
            .await?;
        let results = invoke(&mut store, &utxo, method, params).await?;
        let storage = utxo.storage(&self.storage).call_get(&mut store).await?;
        utxo.drop(&mut store).await?;
        let context = if expected_drop {
            context
        } else {
            drop(context);
            store
                .data_mut()
                .table
                .delete(Resource::<Arc<Mutex<UtxoCtx>>>::new_own(rep))?
        };
        let context = Arc::into_inner(context)
            .context("reloaded UTXO context still has owners")?
            .into_inner()
            .unwrap();
        ensure!(
            context.methods.is_empty(),
            "reloaded UTXO kept active methods"
        );
        ensure!(
            context.dropped == expected_drop,
            "reloaded UTXO had unexpected drop state"
        );
        ensure!(
            store.data().outputs.is_empty(),
            "method replay produced UTXOs"
        );
        ensure_runtime_cleanup(store.data())?;
        Ok(ReplayResult {
            storage,
            results,
            events: store.into_data().events,
        })
    }
}

async fn invoke(
    store: &mut Store<Ctx>,
    utxo: &NativeUtxo,
    method: &MethodExport,
    arguments: &[Val],
) -> wasmtime::Result<Vec<Val>> {
    let mut results = vec![Val::Bool(false); method.ty().results().len()];
    let params = std::iter::once(Val::Resource(utxo.resource())).chain(arguments.iter().cloned());
    utxo.call_method(store, method, params.collect::<Vec<_>>(), &mut results)
        .await?;
    Ok(results)
}
