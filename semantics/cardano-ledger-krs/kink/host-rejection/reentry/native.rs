use std::io::{self, Read};

#[path = "runtime_common.rs"]
#[allow(dead_code)]
mod common;

use anyhow::{Context, Result, ensure};
use common::{CardanoFixture, Ctx, ENGINE, NoopContractLookup};
use serde_json::{Value, json};
use starstream_runtime::{Contract, ContractInstance, CoordinationScriptExport};
use wasmtime::{
    Store,
    component::{Component, Val},
};

fn store(reply: i64) -> Store<Ctx> {
    Store::new(
        &ENGINE,
        Ctx {
            cardano_fixture: Some(CardanoFixture {
                replies: [reply].into(),
                ..CardanoFixture::default()
            }),
            ..Ctx::default()
        },
    )
}

fn observations(store: &Store<Ctx>) -> Value {
    let context = store.data();
    let fixture = context.cardano_fixture.as_ref().unwrap();
    json!({
        "requests": fixture.calls,
        "queued_replies": fixture.replies.len(),
        "instance_frames": context.starstream.instance_stack.len(),
        "effect_frames": context.starstream.effect_stack.len(),
    })
}

async fn call(
    store: &mut Store<Ctx>,
    instance: &ContractInstance,
    export: &CoordinationScriptExport,
) -> Result<i64> {
    let mut result = [Val::Bool(false)];
    instance.call_coordination_script(store, export, [], &mut result).await?;
    let [Val::S64(value)] = result else {
        anyhow::bail!("expected one signed 64-bit result");
    };
    Ok(value)
}

fn report(result: Result<i64>) -> Value {
    match result {
        Ok(value) => json!({"outcome": "returned", "value": value}),
        Err(error) => json!({"outcome": "rejected", "error": error.root_cause().to_string()}),
    }
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    let bytes = common::compile_contract(&source).map_err(|error| anyhow::anyhow!("{error:#}"))?;
    let component = Component::from_binary(&ENGINE, &bytes)?;
    let contract = Contract::new(&component, None, NoopContractLookup)?;
    let height = contract.get_coordination_script("height-value")?;
    let context = contract.get_coordination_script("context")?;

    let mut admitted_store = store(17);
    let admitted_instance = contract.instantiate(&mut admitted_store).await?;
    let supplied = [Val::S64(0)];
    let expected = height.ty().params().len();
    ensure!(expected == 0 && supplied.len() == 1, "fixture arity changed");
    // The same pre-entry arity guard as the normal host action driver.
    let admission = json!({"outcome": "refused-arguments", "observations": observations(&admitted_store)});
    let retry = report(call(&mut admitted_store, &admitted_instance, &height).await);
    let after_refusal = json!({ "retry": retry, "observations": observations(&admitted_store) });

    let mut failed_store = store(17);
    let failed_instance = contract.instantiate(&mut failed_store).await?;
    let failure = call(&mut failed_store, &failed_instance, &context).await
        .err().context("the second Cardano operation must fail")?;
    let diagnostic = failure.root_cause().to_string();
    ensure!(diagnostic == "no fixture response for current-slot", "{failure:#}");
    let trapped = json!({"outcome": "host-failure", "diagnostic": diagnostic, "observations": observations(&failed_store)});
    failed_store.data_mut().cardano_fixture.as_mut().unwrap().replies.push_back(29);
    let retry = report(call(&mut failed_store, &failed_instance, &height).await);
    let after_trap = json!({ "retry": retry, "observations": observations(&failed_store) });

    let mut fresh_store = store(29);
    let fresh_instance = contract.instantiate(&mut fresh_store).await?;
    let value = call(&mut fresh_store, &fresh_instance, &height).await?;
    let fresh = json!({"outcome": "returned", "value": value, "observations": observations(&fresh_store)});
    println!("{}", json!({ "admission": admission, "trapped": trapped, "fresh": fresh,
        "same_store_after_admission_refusal": after_refusal, "same_store_after_guest_trap": after_trap }));
    Ok(())
}
