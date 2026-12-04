//! Run the original token-attach host setup and coordination-script invocations.

use std::sync::{Arc, Mutex};

use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};
use starstream_runtime::{Contract, ContractInstance, Utxo};
use starstream_types::encode_digest;
use wasmtime::component::{Component, Val};
use wasmtime::error::Context as _;
use wasmtime::{AsContextMut as _, Store, ensure};

use super::common::{Ctx, ENGINE, NoopContractLookup, UtxoCtx, compile_contract};

async fn new_holder(
    contract: &Contract<Ctx>,
    store: &mut Store<Ctx>,
    instance: &ContractInstance,
) -> wasmtime::Result<Val> {
    let holder = contract.get_utxo("holder")?;
    let new = contract.get_utxo_main(&holder, "[static]utxo.new")?;
    let context = Arc::new(Mutex::new(UtxoCtx::default()));
    let host_handle = store.data_mut().table.push(Arc::clone(&context))?;
    let resource = host_handle.try_into_resource_any(store.as_context_mut())?;
    let holder: Utxo<_> = instance
        .call_utxo_main(
            store.as_context_mut(),
            &holder,
            &new,
            context,
            [Val::Resource(resource)],
        )
        .await?;
    let host_handle = store.data_mut().table.push(holder)?;
    Ok(Val::Resource(
        host_handle.try_into_resource_any(store.as_context_mut())?,
    ))
}

pub(super) async fn observe(inputs: &Value) -> wasmtime::Result<Value> {
    let encoded = inputs["source"]["$hex"]
        .as_str()
        .context("expected source bytes")?;
    let source = String::from_utf8(hex::decode(encoded)?)?;
    let wasm = compile_contract(&source)?;
    let component = Component::from_binary(&ENGINE, &wasm)?;
    let contract = Contract::new(
        &component,
        &encode_digest(&Sha256::digest(&wasm).into()),
        NoopContractLookup,
    )?;
    let mut store = Store::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    let (script, arguments) = match inputs["script_name"].as_str() {
        Some("move_token") => {
            let source = new_holder(&contract, &mut store, &instance).await?;
            let destination = new_holder(&contract, &mut store, &instance).await?;
            ("move-token", [source, destination])
        }
        Some("attach_any") => {
            let token_export = contract.get_token("my-token")?;
            let mint = contract.get_token_mint(&token_export, "[static]token.my-mint")?;
            let token = instance
                .call_token_mint(&mut store, &token_export, &mint, [])
                .await?;
            let token = store.data_mut().table.push(token)?;
            let token = token.try_into_resource_any(store.as_context_mut())?;
            let destination = new_holder(&contract, &mut store, &instance).await?;
            ("attach-any", [Val::Resource(token), destination])
        }
        _ => wasmtime::bail!("unsupported token input script"),
    };
    let script = contract.get_coordination_script(script)?;
    instance
        .call_coordination_script(&mut store, &script, arguments, [])
        .await?;
    let state = store.into_data();
    ensure!(
        state.starstream.instance_stack.is_empty(),
        "active native instances"
    );
    ensure!(
        state.starstream.effect_stack.is_empty(),
        "active native effect scopes"
    );
    let events = state
        .events
        .into_iter()
        .map(|event| {
            let [Val::U64(count)] = event.params.as_ref() else {
                wasmtime::bail!("unexpected token event arguments {event:?}");
            };
            ensure!(
                event.abi_name.as_ref() == "my-token-events",
                "unexpected token event ABI"
            );
            Ok(json!({ "Event": { "name": &*event.name, "values": [count] } }))
        })
        .collect::<wasmtime::Result<Vec<_>>>()?;
    Ok(json!({ "outcome": "returned", "events": events }))
}
