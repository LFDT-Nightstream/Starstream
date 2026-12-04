//! Read selected embedded-test export labels and arities from actual pinned components.

use std::path::PathBuf;

use serde_json::json;
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_types::FileSystem;
use wasmtime::component::{Component, types::ComponentItem};
use wasmtime::error::Context as _;
use wasmtime::{Engine, Result, bail, ensure, format_err};

fn main() -> Result<()> {
    let mut arguments = std::env::args_os().skip(1);
    let root =
        PathBuf::from(arguments.next().context("missing workspace directory")?).canonicalize()?;
    let entry_path = root.join(arguments.next().context("missing component entry")?);
    ensure!(arguments.next().is_none(), "unexpected argument");
    let graph = ModuleGraph::from_workspace(&mut FileSystem::new(), &root)
        .map_err(|errors| format_err!("native module graph: {errors:?}"))?;
    let entry = graph
        .find_by_path(&entry_path)
        .context("component entry is absent")?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format_err!("native typecheck: {:?}", failure.errors))?;
    let mut selected = None;
    // Compiled providers publish their linkage before the selected consumer is compiled.
    for contract in typed.contract_entries() {
        let compiled = starstream_to_wasm::compile_contract(&typed, contract);
        ensure!(compiled.errors.is_empty(), "{:?}", compiled.errors);
        if contract == entry {
            selected = Some(compiled);
            break;
        }
    }
    let bytes = selected
        .context("selected module is not a contract entry")?
        .to_component()
        .map_err(|error| format_err!("{error:#}"))?;
    let mut config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let component = Component::from_binary(&engine, &bytes)?;

    let mut tests = Vec::new();
    let mut native_names = Vec::new();
    for (name, export) in component.component_type().exports(&engine) {
        let Some(label) = export
            .external_id
            .and_then(|id| id.strip_prefix("starstream:test:"))
        else {
            continue;
        };
        let ComponentItem::ComponentFunc(function) = export.ty else {
            bail!("test external ID on a non-function export");
        };
        tests.push(
            json!({ "label": label, "parameters": function.params().len(),
            "results": function.results().len() }),
        );
        native_names.push(name.to_owned());
    }
    println!(
        "{}",
        json!({ "tests": tests, "native_names": native_names })
    );
    Ok(())
}
