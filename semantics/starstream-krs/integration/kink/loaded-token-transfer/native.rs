//! Observe a token transferred after restoring its prior attachment.

use std::sync::{Arc, Mutex};

use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};
use starstream_runtime::{Contract, ContractInstance, Token, Utxo, UtxoExport};
use starstream_types::encode_digest;
use wasmtime::component::{Component, Val};
use wasmtime::error::Context as _;
use wasmtime::{Store, ensure};

use super::common::{Ctx, ENGINE, Event, NoopContractLookup, UtxoCtx, compile_contract};

type Holder = Utxo<Arc<Mutex<UtxoCtx>>>;

struct SavedHolder {
    fields: Vec<(String, Val)>,
    methods: Vec<(u64, u64, u64, u64)>,
}

fn source(input: &Value) -> wasmtime::Result<String> {
    let hex = input["$hex"]
        .as_str()
        .context("expected Starstream bytes")?;
    Ok(String::from_utf8(hex::decode(hex)?)?)
}

fn contract(source: &str) -> wasmtime::Result<Contract<Ctx>> {
    let wasm = compile_contract(source)?;
    let component = Component::from_binary(&ENGINE, &wasm)?;
    Contract::new(
        &component,
        &encode_digest(&Sha256::digest(&wasm).into()),
        NoopContractLookup,
    )
}

async fn restore_holder(
    store: &mut Store<Ctx>,
    instance: &ContractInstance,
    export: &UtxoExport,
    saved: SavedHolder,
) -> wasmtime::Result<Holder> {
    let cx = Arc::new(Mutex::new(UtxoCtx {
        methods: saved.methods,
        ..UtxoCtx::default()
    }));
    store.data_mut().resources.utxo_id(&cx);
    let context = store.data_mut().table.push(Arc::clone(&cx))?;
    let context = context.try_into_resource_any(&mut *store)?;
    instance
        .load_utxo(
            &mut *store,
            export,
            export.storage().context("missing holder storage export")?,
            cx,
            [Val::Resource(context), Val::Record(saved.fields)],
        )
        .await
}

fn attached_count(fields: &[(String, Val)]) -> wasmtime::Result<i64> {
    match fields {
        [(name, Val::S64(count))] if name == "attached" => Ok(*count),
        _ => Err(wasmtime::format_err!("unexpected token storage {fields:?}")),
    }
}

fn callback(operation: &str, event: &Event) -> wasmtime::Result<Value> {
    let mut parts = operation.split(':');
    let (Some(op), Some(token), Some(holder), None) =
        (parts.next(), parts.next(), parts.next(), parts.next())
    else {
        wasmtime::bail!("unexpected token operation {operation}");
    };
    let token = token.parse::<usize>()?;
    let holder = holder.parse::<usize>()?;
    let [Val::U64(count)] = event.params.as_ref() else {
        wasmtime::bail!("unexpected callback arguments {event:?}");
    };
    ensure!(
        event.abi_name.as_ref() == "my-token-events"
            && matches!(
                (op, event.name.as_ref()),
                ("detach", "detached") | ("attach", "attached")
            ),
        "token operation and callback event disagree"
    );
    let fields = json!({ "token": token, "holder": holder, "count": count });
    Ok(if op == "detach" {
        json!({ "Detach": fields })
    } else {
        json!({ "Attach": fields })
    })
}

pub(super) async fn evaluate(inputs: &Value) -> wasmtime::Result<Value> {
    let payment = contract(&format!(
        "{}\n{}",
        source(&inputs["payment_source"])?,
        source(&inputs["prepare"])?
    ))?;
    let tokens = contract(&format!(
        "contract;\n\n{}\n{}",
        source(&inputs["token_source"])?,
        source(&inputs["transfer"])?
    ))?;
    let holder_export = payment.get_utxo("pay-to-public-key")?;
    let holder_storage = holder_export.storage().context("missing payment storage")?;
    let token_export = tokens.get_token("my-token")?;
    let token_storage = token_export.storage();
    let mut setup = Store::new(&ENGINE, Ctx::default());
    let coordinator = payment.instantiate(&mut setup).await?;
    let token_instance = tokens.instantiate(&mut setup).await?;
    let token = token_instance
        .load_token(
            &mut setup,
            &token_export,
            token_storage,
            [("attached".into(), Val::S64(0))],
        )
        .await
        .map_err(|error| wasmtime::format_err!("setup token load failed: {error:#}"))?;
    setup.data_mut().resources.record_load(&token);
    let handle = setup
        .data_mut()
        .table
        .push(token.clone())?
        .try_into_resource_any(&mut setup)?;
    coordinator
        .call_coordination_script(
            &mut setup,
            &payment.get_coordination_script("prepare-transfer")?,
            [Val::Resource(handle)],
            [],
        )
        .await?;
    let initial_owner = *setup
        .data()
        .resources
        .token_holders
        .get(&0)
        .context("missing setup attachment")?;
    let [source_holder, destination] = setup.data().outputs.as_slice() else {
        wasmtime::bail!("expected two holders in the setup");
    };
    let [source_holder, destination] = [source_holder.clone(), destination.clone()];
    ensure!(
        setup.data_mut().resources.utxo_id(source_holder.context()) == initial_owner,
        "setup did not attach to the source holder"
    );
    let mut snapshots = Vec::new();
    for holder in [source_holder, destination] {
        let methods = holder.context().lock().unwrap().methods.clone();
        let fields = holder.storage(holder_storage).call_get(&mut setup).await?;
        snapshots.push(SavedHolder { methods, fields });
    }
    let token_fields = token.storage(token_storage).call_get(&mut setup).await?;
    let token_initial = attached_count(&token_fields)?;

    let mut store = Store::new(&ENGINE, Ctx::default());
    let token_instance = tokens.instantiate(&mut store).await?;
    let mut holder_handles = Vec::new();
    for saved in snapshots {
        let instance = payment.instantiate(&mut store).await?;
        let holder = restore_holder(&mut store, &instance, &holder_export, saved).await?;
        let handle = store
            .data_mut()
            .table
            .push(holder)?
            .try_into_resource_any(&mut store)?;
        holder_handles.push(Val::Resource(handle));
    }
    let token: Token = token_instance
        .load_token(&mut store, &token_export, token_storage, token_fields)
        .await?;
    store.data_mut().resources.record_load(&token);
    store
        .data_mut()
        .resources
        .token_holders
        .insert(0, initial_owner);
    let handle = store
        .data_mut()
        .table
        .push(token.clone())?
        .try_into_resource_any(&mut store)?;
    let mut args = vec![Val::Resource(handle)];
    args.extend(holder_handles);
    token_instance
        .call_coordination_script(
            &mut store,
            &tokens.get_coordination_script("transfer-loaded")?,
            args,
            [],
        )
        .await
        .map_err(|error| wasmtime::format_err!("transfer-loaded failed: {error:#}"))?;
    let token_final = attached_count(&token.storage(token_storage).call_get(&mut store).await?)?;
    let state = store.data();
    let final_owner = *state
        .resources
        .token_holders
        .get(&0)
        .context("missing final attachment")?;
    ensure!(
        final_owner != initial_owner && state.resources.token_holders.len() == 1,
        "token did not move"
    );
    let [load, detached, attached] = state.resources.token_operations.as_slice() else {
        wasmtime::bail!("expected one load and two callbacks");
    };
    let [detach_event, attach_event] = state.events.as_slice() else {
        wasmtime::bail!("expected two callback events");
    };
    ensure!(
        load == "load:0:my-token"
            && detached == &format!("detach:0:{initial_owner}")
            && attached == &format!("attach:0:{final_owner}"),
        "callbacks did not use the loaded token and its owners"
    );
    let callbacks = [
        callback(detached, detach_event)?,
        callback(attached, attach_event)?,
    ];
    Ok(json!({
        "end": "final",
        "cells": {
            "token_initial": token_initial,
            "token_final": token_final,
            "initial_owner": initial_owner,
            "final_owner": final_owner,
            "callbacks": callbacks,
        },
        "readings": [],
    }))
}
