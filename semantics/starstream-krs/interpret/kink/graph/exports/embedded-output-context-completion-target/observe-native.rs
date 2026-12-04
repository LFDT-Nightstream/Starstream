//! Read the original embedded export and ordered UTXO contexts from pinned Wasmtime.

use std::path::PathBuf;

use serde_json::json;
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_runtime::Contract;
use starstream_types::FileSystem;
use wasmtime::component::{Component, types::ComponentItem};
use wasmtime::error::Context as _;
use wasmtime::{Result, Store, bail, ensure, format_err};

#[allow(dead_code)]
mod common {
    include!(env!("STARSTREAM_PINNED_RUNTIME_COMMON"));
}

use common::{Ctx, ENGINE, NoopContractLookup};

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let mut args = std::env::args_os().skip(1);
    let source = PathBuf::from(args.next().context("missing original source")?).canonicalize()?;
    let name = args.next().context("missing embedded export")?;
    let expected_name = name.to_str().context("invalid embedded export")?;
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
    let component = Component::new(&ENGINE, &bytes)?;
    let types = component.component_type();
    let export = types
        .get_export(&ENGINE, expected_name)
        .context("original export is absent")?;
    let label = export
        .external_id
        .and_then(|id| id.strip_prefix("starstream:test:"))
        .context("export has no embedded test label")?;
    let ComponentItem::ComponentFunc(function) = export.ty else {
        bail!("expected an embedded test function")
    };
    ensure!(
        function.params().len() == 0 && function.results().len() == 0,
        "unexpected embedded test arity"
    );

    let contract = Contract::<Ctx>::new(&component, None, NoopContractLookup)?;
    let function = contract.get_coordination_script(expected_name)?;
    let mut store = Store::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    instance
        .call_coordination_script(&mut store, &function, [], [])
        .await?;
    let outputs = store
        .data()
        .outputs
        .iter()
        .map(|utxo| {
            let context = utxo
                .context()
                .lock()
                .map_err(|_| format_err!("poisoned UTXO output context"))?;
            let methods = context
                .methods
                .iter()
                .map(|&(a, b, c, d)| [a, b, c, d].map(|word| word.to_string()))
                .collect::<Vec<_>>();
            Ok(json!({ "dropped": context.dropped, "methods": methods }))
        })
        .collect::<Result<Vec<_>>>()?;
    println!(
        "{}",
        json!({ "export": expected_name, "label": label, "outputs": outputs })
    );
    Ok(())
}
