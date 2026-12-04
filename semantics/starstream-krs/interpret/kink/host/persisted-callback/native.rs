use std::{
    io::{self, Read},
    sync::{Arc, Mutex},
};

#[path = "/PINNED/starstream-runtime/tests/common/mod.rs"]
#[allow(dead_code)]
mod common;

use anyhow::{Context, Result, ensure};
use common::{Ctx, ENGINE, NoopContractLookup, UtxoCtx, method_hash};
use serde_json::{Value, json};
use starstream_runtime::Contract;
use wasmtime::{
    Store,
    component::{Component, Val},
};

fn checkpoint(record: &[(String, Val)]) -> Result<Value> {
    let [(point, Val::S32(yield_id)), (storage, Val::S64(value)), ..] = record else {
        anyhow::bail!("unexpected Counter checkpoint {record:?}");
    };
    ensure!(point == "yield" && storage == "value");
    Ok(json!({ "point": yield_id, "value": value }))
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    let bytes = common::compile_contract(&source).map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let component = Component::from_binary(&ENGINE, &bytes)?;
    let contract = Contract::<Ctx>::new(&component, None, NoopContractLookup)?;
    let export = contract.get_utxo("counter")?;
    let storage = export.storage().context("counter has no storage export")?;
    let constructor = contract.get_utxo_main(&export, "[static]utxo.new")?;
    let getter = contract.get_utxo_method(&export, "[method]utxo.get")?;

    let mut seed = Store::new(&ENGINE, Ctx::default());
    let provider = contract.instantiate(&mut seed).await?;
    let cx = Arc::new(Mutex::new(UtxoCtx::default()));
    let cx_handle = seed.data_mut().table.push(Arc::clone(&cx))?;
    let cx_handle = cx_handle.try_into_resource_any(&mut seed)?;
    let counter = provider
        .call_utxo_main(
            &mut seed,
            &export,
            &constructor,
            Arc::clone(&cx),
            [Val::Resource(cx_handle)],
        )
        .await?;
    let saved = counter.storage(storage).call_get(&mut seed).await?;
    let methods = cx.lock().unwrap().methods.clone();
    ensure!(
        methods.len() == 2
            && methods.contains(&method_hash("set"))
            && methods.contains(&method_hash("get"))
    );

    let mut observations = serde_json::Map::new();
    for (name, first, second) in [
        ("control", Some("control"), None),
        ("run", Some("run"), None),
        ("fresh", None, None),
        ("control-then-control", Some("control"), Some("control")),
        ("run-then-control", Some("run"), Some("control")),
    ] {
        let mut store = Store::new(&ENGINE, Ctx::default());
        let provider = contract.instantiate(&mut store).await?;
        let cx = Arc::new(Mutex::new(UtxoCtx {
            methods: methods.clone(),
            dropped: false,
        }));
        let cx_handle = store.data_mut().table.push(Arc::clone(&cx))?;
        let cx_handle = cx_handle.try_into_resource_any(&mut store)?;
        let counter = provider
            .load_utxo(
                &mut store,
                &export,
                storage,
                Arc::clone(&cx),
                [Val::Resource(cx_handle), Val::Record(saved.clone())],
            )
            .await?;
        let before = checkpoint(&counter.storage(storage).call_get(&mut store).await?)?;
        let consumer = contract.instantiate(&mut store).await?;
        let (error, reentry_error) = if let Some(first) = first {
            let handle = store.data_mut().table.push(counter.clone())?;
            let handle = handle.try_into_resource_any(&mut store)?;
            let script = contract.get_coordination_script(first)?;
            let error = consumer
                .call_coordination_script(&mut store, &script, [Val::Resource(handle)], [])
                .await
                .err()
                .map(|error| format!("{error:#}"));
            let reentry_error = if let Some(second) = second {
                let script = contract.get_coordination_script(second)?;
                consumer
                    .call_coordination_script(&mut store, &script, [Val::Resource(handle)], [])
                    .await
                    .err()
                    .map(|error| format!("{error:#}"))
            } else {
                None
            };
            (error, reentry_error)
        } else {
            (None, None)
        };
        let after = match counter.storage(storage).call_get(&mut store).await {
            Ok(record) => checkpoint(&record)?,
            Err(error) => json!({ "error": format!("{error:#}") }),
        };
        if error.is_none() {
            let mut read = [Val::Bool(false)];
            counter
                .call_method(
                    &mut store,
                    &getter,
                    [Val::Resource(counter.resource())],
                    &mut read,
                )
                .await?;
            let [Val::S64(value)] = read else {
                anyhow::bail!("unexpected getter result {read:?}");
            };
            ensure!(after["value"].as_i64() == Some(value));
        }
        let data = store.data();
        let events = data
            .events
            .iter()
            .map(|e| {
                ensure!(
                    &*e.abi_name == "hooks" && &*e.name == "log",
                    "unexpected event {e:?}"
                );
                match e.params.as_ref() {
                    [Val::S64(value)] => Ok(*value),
                    _ => anyhow::bail!("unexpected event {e:?}"),
                }
            })
            .collect::<Result<Vec<_>>>()?;
        let effects = &data.starstream.effect_stack;
        let consumer_id = format!("{:?}", consumer.instance());
        ensure!(effects.iter().all(|frame| {
            let (a, b, c, d) = method_hash("hooks#change");
            format!("{:?}", frame.instance) == consumer_id
                && frame.effects_handled.len() == 1
                && frame.effects_handled.contains(&[a, b, c, d])
        }));
        let frames = data.starstream.instance_stack.len();
        let dropped = cx.lock().unwrap().dropped;
        observations.insert(
            name.to_owned(),
            json!({ "before": before, "after": after, "events": events,
            "error": error, "reentry_error": reentry_error,
            "effects": effects.len(), "frames": frames, "dropped": dropped }),
        );
    }

    println!(
        "{}",
        json!({ "seed": checkpoint(&saved)?, "scenarios": observations })
    );
    Ok(())
}
