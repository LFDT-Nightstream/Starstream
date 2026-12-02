//! Observe one test export using the same runtime context as the native snapshot harness.

use std::collections::HashMap;
use std::error::Error;

use serde_json::{Value, json};
use sha2::Digest;
use starstream_compiler::typecheck_modules;
use starstream_runtime::{Contract, ContractLookup};
use starstream_types::encode_digest;
use wasmtime::component::Component;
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
    let description = inputs["test_name"].as_str().ok_or("missing test name")?;
    let (_, graph) = load_fixture(inputs)?;
    let graph = graph.map_err(|errors| format!("could not load embedded test fixture: {errors:?}"))?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format!("embedded test failed typechecking: {:?}", failure.errors))?;
    let mut imports = Imports::default();

    for entry in typed.contract_entries() {
        let compiled = starstream_to_wasm::compile_contract(&typed, entry);
        let bytes = compiled.to_component()?;
        let component = Component::new(&ENGINE, &bytes)?;
        let contract = Contract::<Ctx>::new(&component, None, &imports)?;
        let ty = component.component_type();
        let export = ty.exports(&ENGINE).find_map(|(name, export)| {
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
                    json!({ "outcome": outcome, "error": reason.trim_start_matches("wasm trap: ") })
                }
            };
            return Ok(json!({"end": "final", "cells": cells, "readings": []}));
        }
        imports.0.insert(encode_digest(&sha2::Sha256::digest(&bytes).into()), contract);
    }
    Err(format!("embedded test {description:?} was not exported").into())
}
