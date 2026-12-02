//! Execute the direct host mint, storage read, and burn in the pinned Rust fixture.
use std::io::{Read, stdin, stdout};

#[allow(dead_code)]
#[path = "runtime_common.rs"]
mod common;

use common::{Ctx, ENGINE, NoopContractLookup, compile_contract};
use serde_json::{Value, json};
use starstream_runtime::{Contract, get_coordination_script_instance_import, utxo_imports};
use wasmtime::component::{Component, Val};
use wasmtime::{Store, bail, ensure};

#[tokio::main(flavor = "current_thread")]
async fn main() -> wasmtime::Result<()> {
    let script_mode = std::env::args().nth(1).as_deref() == Some("--script");
    let mut source = String::new();
    stdin().read_to_string(&mut source)?;
    let component = Component::from_binary(&ENGINE, &compile_contract(&source)?)?;
    let component_type = component.component_type();
    ensure!(get_coordination_script_instance_import(&ENGINE, &component_type).is_none());
    ensure!(utxo_imports(&ENGINE, &component_type).next().is_none());
    let contract = Contract::<Ctx>::new(&component, None, NoopContractLookup)?;
    ensure!(contract.utxos().next().is_none());
    ensure!(contract.coordination_script_names().collect::<Vec<_>>() == ["call-token-mint"]);
    let script = contract.get_coordination_script("call-token-mint")?;
    let token_export = contract.get_token("my-token")?;
    ensure!(contract.tokens().map(|(name, _)| name).collect::<Vec<_>>() == ["my-token"]);
    let storage = token_export.storage();
    let mint = contract.get_token_mint(&token_export, "[static]token.my-mint")?;
    let burn = contract.get_token_burn(&token_export, "[static]token.my-burn")?;
    ensure!(
        contract
            .token_mints(&token_export)
            .map(|(name, _)| name)
            .collect::<Vec<_>>()
            == ["[static]token.my-mint"]
    );
    ensure!(
        contract
            .token_burns(&token_export)
            .map(|(name, _)| name)
            .collect::<Vec<_>>()
            == ["[static]token.my-burn"]
    );

    let mut store = Store::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    if script_mode {
        instance
            .call_coordination_script(&mut store, &script, [], &mut [])
            .await?;
        let events = observe_events(store.into_data(), &[10, 1, 20, 1])?;
        serde_json::to_writer(
            stdout().lock(),
            &json!({ "outcome": "returned", "events": events }),
        )?;
        return Ok(());
    }
    let token = instance
        .call_token_mint(&mut store, &token_export, &mint, [])
        .await?;

    let fields = token.storage(storage).call_get(&mut store).await?;
    let [(field, Val::S64(total))] = fields.as_slice() else {
        bail!("unexpected token storage fields {fields:?}");
    };
    ensure!(field == "total" && *total == 1);

    let mut results = [Val::Bool(false)];
    token.call_burn(&mut store, &burn, &mut results).await?;
    let [Val::U64(value)] = results else {
        bail!("unexpected token burn result {results:?}");
    };
    ensure!(value == 1);

    let state = store.into_data();
    let utxo_outputs = state.outputs.len();
    let events = observe_events(state, &[1])?;

    serde_json::to_writer(
        stdout().lock(),
        &json!({
            "storage": { "total": total },
            "burn": { "ty": "U64", "value": value },
            "events": events,
            "utxo_outputs": utxo_outputs,
        }),
    )?;
    Ok(())
}

fn observe_events(state: Ctx, expected: &[u64]) -> wasmtime::Result<Vec<Value>> {
    ensure!(state.table.is_empty());
    ensure!(state.outputs.is_empty());
    ensure!(state.starstream.instance_stack.is_empty());
    ensure!(state.starstream.effect_stack.is_empty());
    ensure!(state.events.len() == expected.len());
    state.events.iter().zip(expected).map(|(event, expected)| {
        let [Val::U64(value)] = event.params.as_ref() else {
            bail!("unexpected token event {event:?}");
        };
        ensure!(event.abi_name.as_ref() == "my-token-events" && event.name.as_ref() == "test" && value == expected);
        Ok(json!({ "abi": event.abi_name.as_ref(), "name": event.name.as_ref(), "values": [value] }))
    }).collect()
}
