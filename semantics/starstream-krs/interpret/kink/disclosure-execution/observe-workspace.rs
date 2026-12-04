//! Read ordered scalar application events from an embedded test and its source modules.

use std::path::PathBuf;

use serde_json::json;
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_runtime::Contract;
use starstream_types::FileSystem;
use wasmtime::component::{Component, Val};
use wasmtime::error::Context as _;
use wasmtime::{Result, Store, bail, ensure, format_err};

#[allow(dead_code)]
mod common {
    include!(concat!(
        env!("STARSTREAM_PINNED_ARCHIVE"),
        "/starstream-runtime/tests/common/mod.rs"
    ));
}

use common::{Ctx, ENGINE, NoopContractLookup};

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let mut args = std::env::args_os().skip(1);
    let source = PathBuf::from(args.next().context("missing workspace entry")?).canonicalize()?;
    let label = args.next().context("missing embedded test label")?;
    let label = label.to_str().context("invalid embedded test label")?;
    ensure!(args.next().is_none(), "unexpected argument");

    let (graph, entry) = ModuleGraph::from_entry(&mut FileSystem::new(), &source)
        .map_err(|errors| format_err!("native module graph: {errors:?}"))?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format_err!("native typecheck: {:?}", failure.errors))?;
    let compiled = starstream_to_wasm::compile_contract(&typed, entry);
    ensure!(compiled.errors.is_empty(), "{:?}", compiled.errors);
    let bytes = compiled
        .to_component()
        .map_err(|error| format_err!("{error:#}"))?;
    let component = Component::from_binary(&ENGINE, &bytes)?;
    let component_type = component.component_type();
    let export = component_type
        .exports(&ENGINE)
        .find_map(|(name, export)| {
            (export.external_id?.strip_prefix("starstream:test:")? == label).then_some(name)
        })
        .context("embedded test label was not exported")?;
    let contract = Contract::<Ctx>::new(&component, None, NoopContractLookup)?;
    let script = contract.get_coordination_script(export)?;
    let mut store = Store::<Ctx>::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    instance
        .call_coordination_script(&mut store, &script, [], [])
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
    println!("{}", json!({ "events": events }));
    Ok(())
}
