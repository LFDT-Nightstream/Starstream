use std::io::{self, Read};

#[path = "/PINNED/starstream-runtime/tests/common/mod.rs"]
#[allow(dead_code)]
mod common;

use anyhow::{Context, Result, ensure};
use common::{Ctx, ENGINE, NoopContractLookup, method_hash};
use serde_json::{Value, json};
use starstream_runtime::Contract;
use wasmtime::{
    Store,
    component::{Component, Val},
};

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    let bytes = common::compile_contract(&source).map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let component = Component::from_binary(&ENGINE, &bytes)?;
    let contract = Contract::new(&component, None, NoopContractLookup)?;
    let entry = contract.get_coordination_script("run")?;
    let export = contract.get_utxo("counter")?;
    let storage = export.storage().context("counter has no storage export")?;

    let mut store = Store::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    let error = instance
        .call_coordination_script(&mut store, &entry, [], [])
        .await
        .err()
        .map(|error| format!("{error:#}"));
    let instance_id = format!("{:?}", instance.instance());
    let data = store.data();
    let events = data
        .events
        .iter()
        .map(|event| -> Result<Value> {
            let [Val::S64(value)] = event.params.as_ref() else {
                anyhow::bail!("expected a signed scalar event");
            };
            Ok(json!({"abi": &*event.abi_name, "name": &*event.name, "value": value}))
        })
        .collect::<Result<Vec<_>>>()?;
    let frames = data.starstream.effect_stack.iter().map(|frame| {
        let (a, b, c, d) = method_hash("hooks#change");
        json!({"id": frame.id, "owner_is_raiser": format!("{:?}", frame.instance) == instance_id,
            "registers_change_only": frame.effects_handled.len() == 1 &&
                frame.effects_handled.contains(&[a, b, c, d])})
    }).collect::<Vec<_>>();
    let instance_frames = data.starstream.instance_stack.len();
    let [output] = data.outputs.as_slice() else {
        anyhow::bail!("expected one host-owned output, got {}", data.outputs.len());
    };
    let output = output.clone();
    let resource_is_same_instance = format!("{:?}", output.instance()) == instance_id;
    let (methods, dropped) = {
        let context = output.context().lock().unwrap();
        let methods = ["set", "get"]
            .into_iter()
            .filter(|name| context.methods.contains(&method_hash(name)))
            .collect::<Vec<_>>();
        ensure!(
            methods.len() == context.methods.len(),
            "unexpected method registration"
        );
        (methods, context.dropped)
    };
    let storage_readback = match output.storage(storage).call_get(&mut store).await {
        Ok(record) => {
            let [
                (yield_name, Val::S32(point)),
                (value_name, Val::S64(value)),
                ..,
            ] = record.as_slice()
            else {
                anyhow::bail!("expected yield and signed storage field: {record:?}");
            };
            ensure!(yield_name == "yield" && value_name == "value");
            json!({"point": point, "value": value})
        }
        Err(error) => json!({"error": format!("{error:#}")}),
    };
    println!(
        "{}",
        json!({
            "error": error, "events": events, "effect_frames": frames, "instance_frames": instance_frames,
            "staged_resource": {"methods": methods, "dropped": dropped, "same_component_instance": resource_is_same_instance, "storage": storage_readback}
        })
    );
    Ok(())
}
