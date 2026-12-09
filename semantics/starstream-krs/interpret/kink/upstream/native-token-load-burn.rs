//! Observe the pinned token storage load and host-initiated burn.

use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};
use starstream_runtime::Contract;
use starstream_types::encode_digest;
use wasmtime::component::{Component, Val};
use wasmtime::error::Context as _;
use wasmtime::{Store, ensure};

use super::common::{Ctx, ENGINE, NoopContractLookup, compile_contract};

pub(super) async fn evaluate(inputs: &Value) -> wasmtime::Result<Value> {
    let source = inputs["source"]["$hex"]
        .as_str()
        .context("expected Starstream source")?;
    let source = String::from_utf8(hex::decode(source)?)?;
    let total = inputs["total"]
        .as_i64()
        .context("expected token storage amount")?;
    let wasm = compile_contract(&source)?;
    let component = Component::from_binary(&ENGINE, &wasm)?;
    let contract = Contract::<Ctx>::new(
        &component,
        &encode_digest(&Sha256::digest(&wasm).into()),
        NoopContractLookup,
    )?;
    let token_export = contract.get_token("my-token")?;
    let storage = token_export.storage();
    let burn = contract.get_token_burn(&token_export, "[static]token.my-burn")?;
    let mut store = Store::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    let token = instance
        .load_token(
            &mut store,
            &token_export,
            storage,
            [("total".into(), Val::S64(total))],
        )
        .await?;
    let fields = token.storage(storage).call_get(&mut store).await?;
    let [(name, Val::S64(loaded_total))] = fields.as_slice() else {
        return Err(wasmtime::format_err!(
            "unexpected token storage fields: {fields:?}"
        ));
    };
    ensure!(name == "total", "unexpected token storage field: {name}");
    let mut results = [Val::Bool(false)];
    token.call_burn(&mut store, &burn, [], &mut results).await?;
    let [Val::U64(amount)] = results else {
        return Err(wasmtime::format_err!(
            "unexpected token burn result: {results:?}"
        ));
    };
    let state = store.into_data();
    let events = state
        .events
        .iter()
        .map(|event| {
            let [Val::U64(amount)] = event.params.as_ref() else {
                return Err(wasmtime::format_err!(
                    "unexpected token burn event: {event:?}"
                ));
            };
            Ok(json!({ "abi": event.abi_name.as_ref(), "name": event.name.as_ref(), "amount": amount }))
        })
        .collect::<wasmtime::Result<Vec<_>>>()?;
    Ok(json!({
        "end": "final",
        "cells": {
            "storage": { "total": loaded_total },
            "amount": amount,
            "events": events,
            "cleanup": {
                "host_resources_empty": state.table.is_empty(),
                "outputs_empty": state.outputs.is_empty(),
                "instance_stack_empty": state.starstream.instance_stack.is_empty(),
                "effect_stack_empty": state.starstream.effect_stack.is_empty(),
            }
        },
        "readings": []
    }))
}
