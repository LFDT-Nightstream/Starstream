//! Observe the original score coordination call with its native runtime host.

use std::io::{self, Read};

use serde_json::{Value, json};
use starstream_runtime::{Contract, get_coordination_script_instance_import, utxo_imports};
use wasmtime::component::{Component, Val};
use wasmtime::error::Context as _;
use wasmtime::{Store, bail, ensure};

mod load_active;
mod load_prefix;
#[allow(dead_code)]
mod runtime_common;
use runtime_common::{Ctx, ENGINE, NoopContractLookup, compile_contract};

async fn observe(source: &str) -> wasmtime::Result<Value> {
    let wasm = compile_contract(source)?;
    let component = Component::from_binary(&ENGINE, &wasm)?;
    let ty = component.component_type();
    ensure!(
        get_coordination_script_instance_import(&ENGINE, &ty).is_none(),
        "unexpected imported coordinator"
    );
    ensure!(
        utxo_imports(&ENGINE, &ty).next().is_none(),
        "unexpected imported UTXO"
    );
    let contract = Contract::<Ctx>::new(&component, None, NoopContractLookup)?;
    let export = contract.get_utxo("score-progress")?;
    let storage = export
        .storage()
        .context("missing score storage interface")?;
    let script = contract.get_coordination_script("example")?;
    let mut store = Store::<Ctx>::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    instance
        .call_coordination_script(&mut store, &script, [], [])
        .await?;

    let [output] = store.data().outputs.as_slice() else {
        bail!(
            "expected one score output, observed {}",
            store.data().outputs.len()
        )
    };
    let output = output.clone();
    let (methods, dropped) = {
        let context = output.context().lock().unwrap();
        (context.methods.clone(), context.dropped)
    };
    let fields = output.storage(storage).call_get(&mut store).await?;
    let fields: Vec<_> = fields
        .iter()
        .map(|(name, field)| {
            let observation = match field {
                Val::S32(val) => json!({ "name": name, "type": "s32", "value": val.to_string() }),
                Val::S64(val) => json!({ "name": name, "type": "s64", "value": val.to_string() }),
                _ => bail!("unexpected field {name} with value {field:?}"),
            };
            Ok(observation)
        })
        .collect::<wasmtime::Result<_>>()?;
    let events: Vec<_> = store
        .data()
        .events
        .iter()
        .map(|event| json!({"abi": event.abi_name.as_ref(), "name": event.name.as_ref()}))
        .collect();
    output.drop(&mut store).await?;
    Ok(json!({
        "output_count": store.data().outputs.len(),
        "fields": fields,
        "methods": methods.iter().map(|(a,b,c,d)| [a,b,c,d].map(|word| word.to_string())).collect::<Vec<_>>(),
        "dropped": dropped,
        "events": events,
    }))
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> wasmtime::Result<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    let observation = match std::env::args().nth(1).as_deref() {
        Some("--load-prefix") => load_prefix::observe(&source).await?,
        Some("--load-active") => load_active::observe(&source).await?,
        _ => observe(&source).await?,
    };
    println!("{observation}");
    Ok(())
}
