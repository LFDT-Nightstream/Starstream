//! Observe a test or zero-argument script export in the native runtime context.

use std::collections::HashMap;
use std::error::Error;

use serde_json::{Value, json};
use sha2::Digest;
use starstream_compiler::typecheck_modules;
use starstream_runtime::{Contract, ContractLookup};
use starstream_to_wasm::to_kebab_case;
use starstream_types::encode_digest;
use wasmtime::component::{Component, Val};
use wasmtime::{Store, Trap};

use super::common::{Ctx, ENGINE};
use super::diagnostics::load_fixture;

#[derive(Default)]
struct Imports(HashMap<String, Contract<Ctx>>);

impl ContractLookup<Ctx> for &Imports {
    fn get_contract(&self, id: &str) -> wasmtime::Result<Contract<Ctx>> {
        self.0.get(id).cloned().ok_or_else(|| wasmtime::format_err!("missing contract {id}"))
    }
}

pub(super) async fn evaluate(inputs: &Value) -> Result<Value, Box<dyn Error>> {
    let selected = |field: &str| inputs[field].as_str().filter(|value| !value.is_empty());
    let selector = match (selected("test_name"), selected("script_name")) {
        (Some(description), None) => (description, true),
        (None, Some(name)) => (name, false),
        _ => return Err("select exactly one test or script".into()),
    };
    let (description, embedded) = selector;
    let script_name = to_kebab_case(description);
    let (_, graph) = load_fixture(inputs)?;
    let graph = graph.map_err(|errors| format!("could not load invocation fixture: {errors:?}"))?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format!("invocation fixture failed typechecking: {:?}", failure.errors))?;
    let mut imports = Imports::default();

    for entry in typed.contract_entries() {
        let compiled = starstream_to_wasm::compile_contract(&typed, entry);
        let bytes = compiled.to_component()?;
        let external_id = encode_digest(&sha2::Sha256::digest(&bytes).into());
        let component = Component::new(&ENGINE, &bytes)?;
        let contract = Contract::<Ctx>::new(&component, &external_id, &imports)?;
        let ty = component.component_type();
        let export = ty.exports(&ENGINE).find_map(|(name, export)| {
            if !embedded {
                return (name == script_name).then_some(name);
            }
            let label = export.external_id?.strip_prefix("starstream:test:")?;
            let label = if label.is_empty() { name } else { label };
            (label == description).then_some(name)
        });
        if let Some(name) = export {
            let script = contract.get_coordination_script(name)?;
            let mut store = Store::new(&ENGINE, Ctx::default());
            let instance = contract.instantiate(&mut store).await?;
            let result = instance.call_coordination_script(&mut store, &script, &[], &mut []).await;
            let cells = match result {
                Ok(_) if inputs["scalar_events"] == true => {
                    let events = scalar_events(&store)?;
                    let mut observed = json!({"outcome": "returned", "scalar_events": events});
                    if inputs["utxo_outputs"] == true {
                        let outputs = store.data().outputs.iter().map(|utxo| {
                            let context = utxo.context().lock().map_err(|_| "poisoned UTXO output context")?;
                            let methods = context.methods.iter().map(|&(a, b, c, d)| {
                                [a, b, c, d].map(|word| word.to_string())
                            }).collect::<Vec<_>>();
                            Ok::<_, Box<dyn Error>>(json!({"dropped": context.dropped, "methods": methods}))
                        }).collect::<Result<Vec<_>, _>>()?;
                        observed["utxo_outputs"] = json!(outputs);
                    }
                    observed
                }
                Ok(_) => {
                    let ctx = store.into_data();
                    let outputs = ctx.outputs.iter().map(|utxo| utxo.context().lock()).collect::<Vec<_>>();
                    json!({
                        "outcome": "returned",
                        "events": format!("{:#?}", ctx.events),
                        "outputs": format!("{outputs:#?}"),
                    })
                }
                Err(error) => {
                    let reason = error.chain().last().map(|cause| cause.to_string()).unwrap_or_default();
                    let outcome = if reason.starts_with("effect not handled:") {
                        "unhandled-effect"
                    } else if error.downcast_ref::<Trap>().is_some() {
                        "trap"
                    } else {
                        "other-runtime-error"
                    };
                    let mut observed = json!({ "outcome": outcome, "error": reason.trim_start_matches("wasm trap: ") });
                    if inputs["scalar_events"] == true {
                        let events = scalar_events(&store)?;
                        observed["scalar_events"] = json!(events);
                    }
                    observed
                }
            };
            return Ok(json!({"end": "final", "cells": cells, "readings": []}));
        }
        imports.0.insert(external_id, contract);
    }
    Err(format!("the selected entry {description:?} was not exported").into())
}

fn scalar_events(store: &Store<Ctx>) -> Result<Vec<Value>, Box<dyn Error>> {
    store.data().events.iter().map(|event| {
        let values = event.params.iter().map(scalar_event_value).collect::<Result<Vec<_>, _>>()?;
        Ok(json!({
            "abi": event.abi_name.as_ref(),
            "name": event.name.as_ref(),
            "values": values,
        }))
    }).collect()
}

fn scalar_event_value(value: &Val) -> Result<Value, Box<dyn Error>> {
    Ok(match value {
        Val::Bool(value) => json!(value),
        Val::S8(value) => json!(value),
        Val::U8(value) => json!(value),
        Val::S16(value) => json!(value),
        Val::U16(value) => json!(value),
        Val::S32(value) => json!(value),
        Val::U32(value) => json!(value),
        Val::S64(value) => json!(value),
        Val::U64(value) => json!(value),
        _ => return Err(format!("expected a scalar event value, got {value:?}").into()),
    })
}
