//! Observe scalar disclosure using the pinned native runtime and original source.

#[allow(dead_code)]
mod runtime_common {
    include!(concat!(
        env!("STARSTREAM_PINNED_ARCHIVE"),
        "/starstream-runtime/tests/common/mod.rs"
    ));
}

use std::sync::{Arc, Mutex};

use runtime_common::{Ctx, ENGINE, NoopContractLookup, UtxoCtx, compile_contract};
use serde_json::{Value, json};
use starstream_runtime::Contract;
use wasmtime::component::{Component, Val};
use wasmtime::error::Context as _;
use wasmtime::{Result, Store, bail, ensure, format_err};

async fn observe_constructor(contract: &Contract<Ctx>, arguments: [i64; 2]) -> Result<Value> {
    let mut store = Store::<Ctx>::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    let export = contract.get_utxo("counter")?;
    let constructor = contract.get_utxo_main(&export, "[static]utxo.update")?;
    let storage = export
        .storage()
        .context("missing Counter storage interface")?;
    let context = Arc::new(Mutex::new(UtxoCtx::default()));
    let context_resource = store.data_mut().table.push(context.clone())?;
    let context_resource = context_resource.try_into_resource_any(&mut store)?;
    let [x, y] = arguments;
    let utxo = instance
        .call_utxo_main(
            &mut store,
            &export,
            &constructor,
            context,
            [Val::Resource(context_resource), Val::S64(x), Val::S64(y)],
        )
        .await?;
    let fields = utxo.storage(storage).call_get(&mut store).await?;
    let multiplier = fields
        .into_iter()
        .find_map(|(name, value)| {
            if name == "multiplier"
                && let Val::S64(value) = value
            {
                Some(value)
            } else {
                None
            }
        })
        .context("Counter storage has no i64 multiplier")?;
    ensure!(
        store.data().events.is_empty(),
        "unexpected constructor application event"
    );
    Ok(json!({ "storage": { "multiplier": multiplier }, "arguments": arguments }))
}

async fn observe_embedded(
    contract: &Contract<Ctx>,
    component: &Component,
    label: &str,
) -> Result<Value> {
    let component_ty = component.component_type();
    let name = component_ty
        .exports(&ENGINE)
        .find_map(|(name, export)| {
            (export.external_id?.strip_prefix("starstream:test:")? == label).then_some(name)
        })
        .context("embedded test label was not exported")?;
    let script = contract.get_coordination_script(name)?;
    let mut store = Store::<Ctx>::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    instance
        .call_coordination_script(&mut store, &script, &[], &mut [])
        .await?;
    let events = store
        .data()
        .events
        .iter()
        .map(|event| {
            ensure!(
                event.abi_name.as_ref() == "observations" && event.name.as_ref() == "value",
                "unexpected event identity"
            );
            let [Val::S64(value)] = &*event.params else {
                bail!("expected one i64 application event");
            };
            Ok(*value)
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(json!({ "events": events }))
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let mut args = std::env::args().skip(1);
    let source_path = args.next().context("missing source path")?;
    let mode = args.next().context("missing execution mode")?;
    let source = std::fs::read_to_string(source_path).map_err(|error| format_err!("{error}"))?;
    let bytes = compile_contract(&source)?;
    let component = Component::from_binary(&ENGINE, &bytes)?;
    let contract = Contract::<Ctx>::new(&component, None, NoopContractLookup)?;
    let observation = match mode.as_str() {
        "constructor" => {
            let supplied = args.next().context("missing constructor arguments")?;
            let cases: Vec<[i64; 2]> =
                serde_json::from_str(&supplied).map_err(|error| format_err!("{error}"))?;
            let mut values = Vec::new();
            for arguments in cases {
                values.push(observe_constructor(&contract, arguments).await?);
            }
            json!(values)
        }
        "test" => {
            observe_embedded(
                &contract,
                &component,
                &args.next().context("missing test label")?,
            )
            .await?
        }
        _ => bail!("unknown execution mode {mode}"),
    };
    ensure!(args.next().is_none(), "unexpected argument");
    println!("{observation}");
    Ok(())
}
