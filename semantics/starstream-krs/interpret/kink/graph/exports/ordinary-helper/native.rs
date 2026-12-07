//! Native component export lookup for the original ordinary-helper workspace.

use std::path::Path;

use anyhow::{Context, Result, anyhow, ensure};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_compiler::{TypecheckOptions, typecheck_modules};
use starstream_runtime::Contract;
use starstream_types::encode_digest;
use wasmtime::{
    Engine, Store,
    component::{Component, Val},
};

use super::fixture::load_fixture;
use super::proving_harness::{Ctx, NoopContractLookup};

pub(super) async fn observe(inputs: &Value) -> Result<Value> {
    let (entry_path, graph) =
        load_fixture(inputs, Path::new(".")).map_err(|error| anyhow!("{error}"))?;
    let graph = graph.map_err(|errors| anyhow!("native helper graph: {errors:?}"))?;
    let entry = graph
        .find_by_path(&entry_path)
        .context("missing native helper entry")?;
    let typed = typecheck_modules(&graph, TypecheckOptions::default())
        .map_err(|failure| anyhow!("native helper typecheck: {:?}", failure.errors))?;
    let compiled = starstream_to_wasm::compile_contract(&typed, entry);
    ensure!(
        compiled.errors.is_empty(),
        "native helper compilation: {:?}",
        compiled.errors
    );
    let wasm = compiled
        .to_component()
        .map_err(|error| anyhow!("{error:?}"))?;
    let mut config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let component = Component::from_binary(&engine, &wasm)?;
    let digest = Sha256::digest(&wasm).into();
    let contract = Contract::<Ctx>::new(&component, &encode_digest(&digest), NoopContractLookup)?;
    let name = inputs["target"]["name"]
        .as_str()
        .context("missing requested coordination-script name")?;
    let is_exported = contract
        .coordination_script_names()
        .any(|export| export == name);
    let lookup = contract.get_coordination_script(name);
    if !is_exported {
        ensure!(
            lookup.is_err(),
            "native lookup exposes a name absent from the interface"
        );
        return Ok(json!({
            "end": "rejected",
            "refused": { "end": "crate::configuration::refused", "reason": "unknown-export" },
            "readings": [],
        }));
    }

    let export = lookup?;
    let arguments: Vec<i64> = serde_json::from_value(inputs["target"]["arguments"].clone())?;
    let arguments: Vec<_> = arguments.into_iter().map(Val::S64).collect();
    let mut store = Store::new(&engine, Ctx::default());
    let mut results = [Val::S64(0)];
    contract
        .instantiate(&mut store)
        .await?
        .call_coordination_script(&mut store, &export, &arguments, &mut results)
        .await?;
    let [Val::S64(value)] = results else {
        return Err(anyhow!("native helper export did not return an i64"));
    };
    Ok(json!({
        "end": "final",
        "cells": {
            "outcome": "completed",
            "reason": "",
            "guest_outcome": { "Returned": { "ty": "I64", "value": value, "resources": {} } },
        },
        "readings": [],
    }))
}
