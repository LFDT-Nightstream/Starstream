use std::sync::{Arc, Mutex};

use serde_json::{json, Value};
use starstream_runtime::{Contract, Utxo, UtxoExport};
use wasmtime::component::{Component, Val};
use wasmtime::error::Context as _;
use wasmtime::{bail, ensure, Engine, Store, Trap};

#[allow(dead_code)]
mod runtime_common {
    include!(env!("STARSTREAM_PINNED_RUNTIME_COMMON"));
}
use runtime_common::{compile_contract, method_hash, Ctx, NoopContractLookup, UtxoCtx};

type RuntimeUtxo = Utxo<Arc<Mutex<UtxoCtx>>>;
const RPC_FUEL: u64 = 1_000_000;

struct Saved {
    storage: Vec<(String, Val)>,
    methods: Vec<(u64, u64, u64, u64)>,
}

async fn restore(
    engine: &Engine,
    contract: &Contract<Ctx>,
    export: &UtxoExport,
    saved: &Saved,
) -> wasmtime::Result<(Store<Ctx>, RuntimeUtxo)> {
    let mut store = Store::<Ctx>::new(engine, Ctx::default());
    store.set_fuel(RPC_FUEL)?;
    let context = Arc::new(Mutex::new(UtxoCtx { methods: saved.methods.clone(), dropped: false }));
    let resource = store.data_mut().table.push(context.clone())?;
    let resource = resource.try_into_resource_any(&mut store)?;
    let instance = contract.instantiate(&mut store).await?;
    let storage = export.storage().context("Spinner storage export missing")?;
    let utxo = instance.load_utxo(
        &mut store, export, storage, context,
        [Val::Resource(resource), Val::Record(saved.storage.clone())],
    ).await?;
    ensure!(utxo.storage(storage).call_get(&mut store).await? == saved.storage);
    Ok((store, utxo))
}

fn storage_view(fields: &[(String, Val)]) -> wasmtime::Result<Value> {
    let mut state = serde_json::Map::new();
    for (name, value) in fields {
        let value = match value {
            Val::S32(value) => json!(value),
            Val::S64(value) => json!(value),
            Val::U64(value) => json!(value),
            _ => bail!("unexpected Spinner storage field {name} = {value:?}"),
        };
        ensure!(state.insert(name.clone(), value).is_none());
    }
    ensure!(state["yield"] == json!(1));
    ensure!(state["n"] == json!(0));
    Ok(json!(state))
}

async fn observe(source: &str) -> wasmtime::Result<Value> {
    let wasm = compile_contract(source)?;
    let mut config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut config);
    config.consume_fuel(true);
    let engine = Engine::new(&config)?;
    let component = Component::from_binary(&engine, &wasm)?;
    let contract = Contract::<Ctx>::new(&component, None, NoopContractLookup)?;
    let export = contract.get_utxo("spinner")?;
    let storage = export.storage().context("Spinner storage export missing")?;
    let create = contract.get_coordination_script("create")?;
    let mut constructor = Store::<Ctx>::new(&engine, Ctx::default());
    constructor.set_fuel(RPC_FUEL)?;
    let instance = contract.instantiate(&mut constructor).await?;
    instance.call_coordination_script(&mut constructor, &create, [], []).await?;
    let [created] = constructor.data().outputs.as_slice() else {
        bail!("expected exactly one output after create");
    };
    let created = created.clone();
    let methods = {
        let context = created.context().lock().unwrap();
        ensure!(!context.dropped);
        ensure!(context.methods == ["get", "spin", "fail"].map(method_hash));
        context.methods.clone()
    };
    let saved = Saved { methods, storage: created.storage(storage).call_get(&mut constructor).await? };
    let state = storage_view(&saved.storage)?;
    ensure!(constructor.data().events.is_empty());

    let (mut spinning_store, spinning) = restore(&engine, &contract, &export, &saved).await?;
    let spin = contract.get_utxo_method(&export, "[method]utxo.spin")?;
    let exhausted = spinning.call_method(
        &mut spinning_store, &spin, [Val::Resource(spinning.resource())], &mut [],
    ).await.expect_err("spin must exhaust the original test fuel budget");
    ensure!(exhausted.downcast_ref::<Trap>() == Some(&Trap::OutOfFuel));

    let (mut failing_store, failing) = restore(&engine, &contract, &export, &saved).await?;
    let fail = contract.get_utxo_method(&export, "[method]utxo.fail")?;
    let error = failing.call_method(
        &mut failing_store, &fail, [Val::Resource(failing.resource())], &mut [],
    ).await.expect_err("explicit error must trap");
    ensure!(error.downcast_ref::<Trap>() == Some(&Trap::UnreachableCodeReached));

    let (mut getter_store, getter) = restore(&engine, &contract, &export, &saved).await?;
    let get = contract.get_utxo_method(&export, "[method]utxo.get")?;
    let mut results = [Val::Bool(false)];
    getter.call_method(
        &mut getter_store, &get, [Val::Resource(getter.resource())], &mut results,
    ).await?;
    let [Val::U64(value)] = results else {
        bail!("expected unsigned getter result; got {results:?}");
    };
    ensure!(getter.storage(storage).call_get(&mut getter_store).await? == saved.storage);
    ensure!(getter_store.data().events.is_empty());

    Ok(json!({
        "created": { "count": 1, "state": state, "registration_order": ["get", "spin", "fail"] },
        "spin": { "trap": "out-of-fuel", "budget": RPC_FUEL },
        "fail": { "trap": "unreachable", "detail": error.downcast_ref::<Trap>().unwrap().to_string() },
        "get": { "type": "U64", "value": value, "same_saved_suspension": true },
    }))
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> wasmtime::Result<()> {
    let source = std::env::args_os().nth(1).context("missing Spinner source")?;
    let source = std::fs::read_to_string(source)?;
    if let Some(path) = std::env::args_os().nth(2) {
        std::fs::write(path, compile_contract(&source)?)?;
    } else {
        println!("{}", observe(&source).await?);
    }
    Ok(())
}
