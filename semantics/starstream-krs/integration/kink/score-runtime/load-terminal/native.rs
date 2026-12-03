//! Observe the original score getters after the native constructor retires.

use std::io::{self, Read};

use serde::Deserialize;
use serde_json::{Value, json};
use starstream_runtime::{Contract, StorageExport};
use wasmtime::component::{Component, Val};
use wasmtime::error::Context as _;
use wasmtime::{bail, ensure};

#[allow(dead_code)]
mod load_prefix;
#[allow(dead_code)]
mod runtime_common;

use load_prefix::Session;
use runtime_common::{Ctx, ENGINE, NoopContractLookup, compile_contract};

#[derive(Deserialize)]
struct Action {
    name: String,
    arguments: Vec<u64>,
}

async fn call(
    contract: &Contract<Ctx>,
    export: &starstream_runtime::UtxoExport,
    session: &mut Session,
    action: &Action,
) -> wasmtime::Result<Value> {
    let name = format!("[method]utxo.{}", action.name.replace('_', "-"));
    let method = contract.get_utxo_method(export, &name)?;
    let parameters = std::iter::once(Val::Resource(session.utxo.resource()))
        .chain(action.arguments.iter().copied().map(Val::U64))
        .collect::<Vec<_>>();
    let mut result = vec![Val::Bool(false); method.ty().results().len()];
    session
        .utxo
        .call_method(&mut session.store, &method, parameters, &mut result)
        .await?;
    match result.as_slice() {
        [] => Ok(json!({ "ty": "Unit", "value": "Unit" })),
        [Val::U64(value)] => Ok(json!({ "ty": "U64", "value": value })),
        _ => bail!("unexpected score method result {result:?}"),
    }
}

async fn read_storage(
    session: &mut Session,
    storage: &StorageExport,
) -> wasmtime::Result<Vec<(String, Val)>> {
    session
        .utxo
        .storage(storage)
        .call_get(&mut session.store)
        .await
}

fn terminal_storage(fields: &[(String, Val)]) -> wasmtime::Result<Value> {
    let [
        (y, Val::S32(1)),
        (c, Val::S64(chips)),
        (m, Val::S64(mult)),
        (yi, Val::S32(0)),
        (yv, Val::S32(0)),
    ] = fields
    else {
        bail!("unexpected terminal score storage {fields:?}")
    };
    ensure!(
        [y, c, m, yi, yv].map(String::as_str) == ["yield", "chips", "mult", "yield1", "yield1-v1"]
    );
    Ok(json!({ "chips": *chips as u64, "mult": *mult as u64 }))
}

fn dropped(session: &Session) -> wasmtime::Result<bool> {
    let context = session.context.lock().unwrap();
    ensure!(context.methods.is_empty());
    Ok(context.dropped)
}

async fn observe(source: &str) -> wasmtime::Result<Value> {
    let actions: Vec<Action> = serde_json::from_str(include_str!("load-active-actions.json"))
        .context("invalid score action list")?;
    let wasm = compile_contract(source)?;
    let component = Component::from_binary(&ENGINE, &wasm)?;
    let contract = Contract::<Ctx>::new(&component, None, NoopContractLookup)?;
    let export = contract.get_utxo("score-progress")?;
    let storage = export
        .storage()
        .context("missing score storage interface")?;
    let mut live = Session::open(&contract, &export, None).await?;
    for action in &actions {
        call(&contract, &export, &mut live, action).await?;
    }

    let checkpoint = terminal_storage(&read_storage(&mut live, storage).await?)?;
    ensure!(dropped(&live)?);
    let [event] = live.store.data().events.as_slice() else {
        bail!("expected one finish event")
    };
    ensure!(event.abi_name.as_ref() == "score");
    let [Val::U64(value)] = event.params.as_ref() else {
        bail!("unexpected finish event payload {:?}", event.params)
    };
    let live_events =
        vec![json!({"name": event.name.as_ref(), "values": [{"ty": "U64", "value": value}]})];

    let mut calls = Vec::new();
    for name in ["get_chips", "get_mult"] {
        let action = Action {
            name: name.into(),
            arguments: Vec::new(),
        };
        let saved = read_storage(&mut live, storage).await?;
        let live_result = call(&contract, &export, &mut live, &action).await?;
        let live_storage = read_storage(&mut live, storage).await?;
        ensure!(live_storage == saved);
        let mut fresh = Session::open(&contract, &export, Some((storage, saved))).await?;
        let fresh_result = call(&contract, &export, &mut fresh, &action).await?;
        let fresh_storage = read_storage(&mut fresh, storage).await?;
        ensure!(fresh_storage == live_storage);
        ensure!(live_result == fresh_result);
        ensure!(dropped(&live)?);
        ensure!(!dropped(&fresh)?);
        ensure!(fresh.store.data().events.is_empty());
        calls.push(json!({
            "name": name,
            "live": { "result": live_result, "storage": terminal_storage(&live_storage)? },
            "fresh": { "result": fresh_result, "storage": terminal_storage(&fresh_storage)? },
            "fresh_event_count": fresh.store.data().events.len(),
        }));
        fresh.release().await?;
    }
    ensure!(live.store.data().events.len() == live_events.len());
    live.release().await?;
    Ok(json!({ "checkpoint": checkpoint, "calls": calls, "live_events": live_events }))
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> wasmtime::Result<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    println!("{}", observe(&source).await?);
    Ok(())
}
