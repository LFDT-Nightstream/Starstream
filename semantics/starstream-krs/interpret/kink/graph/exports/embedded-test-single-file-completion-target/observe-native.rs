//! Read embedded-test external IDs and arities from an original single-file component.

use std::path::PathBuf;

use serde_json::json;
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_types::FileSystem;
use wasmtime::component::{Component, types::ComponentItem};
use wasmtime::error::Context as _;
use wasmtime::{Engine, Result, bail, ensure, format_err};

fn main() -> Result<()> {
    let mut arguments = std::env::args_os().skip(1);
    let path = PathBuf::from(arguments.next().context("missing original source path")?);
    ensure!(arguments.next().is_none(), "unexpected argument");
    let (graph, entry) = ModuleGraph::from_entry(&mut FileSystem::new(), &path)
        .map_err(|errors| format_err!("native module graph: {errors:?}"))?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format_err!("native typecheck: {:?}", failure.errors))?;
    let compiled = starstream_to_wasm::compile_contract(&typed, entry);
    ensure!(compiled.errors.is_empty(), "{:?}", compiled.errors);
    let bytes = compiled
        .to_component()
        .map_err(|error| format_err!("{error:#}"))?;
    let mut config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let component = Component::from_binary(&engine, &bytes)?;

    let mut tests = Vec::new();
    for (_, export) in component.component_type().exports(&engine) {
        let Some(label) = export
            .external_id
            .and_then(|external_id| external_id.strip_prefix("starstream:test:"))
        else {
            continue;
        };
        let ComponentItem::ComponentFunc(function) = export.ty else {
            bail!("embedded-test external ID on a non-function export");
        };
        tests.push(json!({
            "label": label,
            "parameters": function.params().len(),
            "results": function.results().len(),
        }));
    }
    println!("{}", json!(tests));
    Ok(())
}
