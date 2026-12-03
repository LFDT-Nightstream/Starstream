use std::io::{self, Read};

#[path = "runtime_common.rs"]
#[allow(dead_code)]
mod common;

use common::{Ctx, ENGINE, NoopContractLookup};
use serde_json::{Map, Value, json};
use starstream_runtime::Contract;
use wasmtime::{Store, component::Component};

#[tokio::main(flavor = "current_thread")]
async fn main() -> anyhow::Result<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    let bytes = common::compile_contract(&source).map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let component = Component::from_binary(&ENGINE, &bytes)?;
    let contract = Contract::new(&component, None, NoopContractLookup)?;
    let fail = contract.get_coordination_script("fail-under-handler")?;
    let probe = contract.get_coordination_script("probe")?;
    let healthy = contract.get_coordination_script("healthy")?;

    let mut experiments = Map::new();
    for (name, prior_failure, reuse_instance, clear_scopes, export) in [
        ("same_instance_healthy", true, true, false, &healthy),
        ("new_instance_healthy", true, false, false, &healthy),
        ("new_instance_probe", true, false, false, &probe),
        (
            "new_instance_probe_after_explicit_clear",
            true,
            false,
            true,
            &probe,
        ),
        ("fresh_store_healthy", false, true, false, &healthy),
        ("fresh_store_probe", false, true, false, &probe),
    ] {
        let mut store = Store::new(&ENGINE, Ctx::default());
        let first = contract.instantiate(&mut store).await?;
        let failure = if prior_failure {
            let error = first
                .call_coordination_script(&mut store, &fail, [], [])
                .await
                .expect_err("the unhandled Reject effect must fail");
            Some(json!({
                "error": format!("{error:#}"),
                "instance_frames": store.data().starstream.instance_stack.len(),
                "effect_frames": store.data().starstream.effect_stack.len(),
            }))
        } else {
            None
        };
        if clear_scopes {
            store.data_mut().starstream.effect_stack.clear();
        }
        let first_identity = format!("{:?}", first.instance());
        let second = if reuse_instance {
            first
        } else {
            contract.instantiate(&mut store).await?
        };
        let second_identity = format!("{:?}", second.instance());
        let result = second
            .call_coordination_script(&mut store, export, [], [])
            .await;
        experiments.insert(
            name.to_owned(),
            json!({
                "first_instance": first_identity,
                "second_instance": second_identity,
                "failure": failure,
                "next_error": result.err().map(|error| format!("{error:#}")),
                "effect_frames": store.data().starstream.effect_stack.len(),
                "instance_frames": store.data().starstream.instance_stack.len(),
                "events": store.data().events.len(),
            }),
        );
    }
    println!("{}", Value::Object(experiments));
    Ok(())
}
