//! Run the original active score methods in one store and replay each from its pre-call storage.

use serde::Deserialize;
use serde_json::{Value, json};
use starstream_runtime::{Contract, MethodExport, StorageExport};
use wasmtime::component::{Component, Val};
use wasmtime::error::Context as _;
use wasmtime::{bail, ensure};

use super::load_prefix::{Session, state};
use super::runtime_common::{Ctx, ENGINE, Event, NoopContractLookup, compile_contract};

#[derive(Deserialize)]
struct Action {
    name: String,
    arguments: Vec<u64>,
}

async fn call(
    session: &mut Session,
    method: &MethodExport,
    action: &Action,
    storage: &StorageExport,
) -> wasmtime::Result<(Value, Vec<(String, Val)>)> {
    let parameters = std::iter::once(Val::Resource(session.utxo.resource()))
        .chain(action.arguments.iter().copied().map(Val::U64))
        .collect::<Vec<_>>();
    let mut results = vec![Val::Bool(false); method.ty().results().len()];
    session
        .utxo
        .call_method(&mut session.store, method, parameters, &mut results)
        .await?;
    let result = match results.as_slice() {
        [] => json!({ "ty": "Unit", "value": "Unit" }),
        [Val::U64(value)] => json!({ "ty": "U64", "value": value }),
        _ => bail!("unexpected score method result {results:?}"),
    };
    let after = session
        .utxo
        .storage(storage)
        .call_get(&mut session.store)
        .await?;
    let context = session.context.lock().unwrap();
    let view = if context.dropped {
        ensure!(context.methods.is_empty());
        let terminal = [
            ("yield", Val::S32(1)),
            ("chips", Val::S64(3)),
            ("mult", Val::S64(8)),
            ("yield1", Val::S32(0)),
            ("yield1-v1", Val::S32(0)),
        ]
        .map(|(name, value)| (name.to_owned(), value));
        ensure!(
            after.as_slice() == terminal,
            "unexpected terminal score storage {after:?}"
        );
        json!({ "status": "retired" })
    } else {
        json!({ "status": "active", "checkpoint": state(&after)? })
    };
    Ok((json!({ "result": result, "state": view }), after))
}

fn events(events: &[Event]) -> wasmtime::Result<Vec<Value>> {
    events
        .iter()
        .map(|event| {
            ensure!(
                event.abi_name.as_ref() == "score",
                "unexpected native event ABI"
            );
            let [Val::U64(value)] = event.params.as_ref() else {
                bail!("unexpected score event parameters {:?}", event.params)
            };
            Ok(json!({ "name": event.name.as_ref(), "values": [{ "ty": "U64", "value": value }] }))
        })
        .collect()
}

pub async fn observe(source: &str) -> wasmtime::Result<Value> {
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
    let initial = live.utxo.storage(storage).call_get(&mut live.store).await?;
    let initial_methods = {
        let context = live.context.lock().unwrap();
        ensure!(!context.dropped);
        context.methods.clone()
    };
    let methods: Vec<_> = initial_methods
        .iter()
        .map(|(a, b, c, d)| [a, b, c, d].map(|word| word.to_string()))
        .collect();
    let constructor = json!({
        "checkpoint": state(&initial)?,
        "methods": methods,
        "events": events(&live.store.data().events)?,
    });
    let mut prior = initial;
    let mut compared = Vec::new();
    for action in actions {
        let name = format!("[method]utxo.{}", action.name.replace('_', "-"));
        let method = contract.get_utxo_method(&export, &name)?;
        let live_event_count = live.store.data().events.len();
        let (live_result, after) = call(&mut live, &method, &action, storage).await?;
        let mut fresh = Session::open(&contract, &export, Some((storage, prior))).await?;
        let (fresh_result, fresh_after) = call(&mut fresh, &method, &action, storage).await?;
        ensure!(
            fresh_after == after,
            "fresh native storage differs on {}",
            action.name
        );
        ensure!(
            fresh.store.data().events == live.store.data().events[live_event_count..],
            "fresh native events differ on {}",
            action.name
        );
        {
            let live_context = live.context.lock().unwrap();
            let fresh_context = fresh.context.lock().unwrap();
            ensure!(live_context.dropped == fresh_context.dropped);
            ensure!(fresh_context.methods.is_empty());
            if !live_context.dropped {
                ensure!(live_context.methods == initial_methods);
            }
        }
        compared.push(json!({
            "name": action.name, "arguments": action.arguments, "live": live_result, "fresh": fresh_result,
            "fresh_events": events(&fresh.store.data().events)?,
        }));
        prior = after;
        fresh.release().await?;
    }

    let live_events = events(&live.store.data().events)?;
    live.release().await?;
    Ok(json!({ "constructor": constructor, "calls": compared, "live_events": live_events }))
}
