//! Read the logical coordinator exports of the pinned workspace component.

use std::path::PathBuf;

use serde_json::json;
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_types::FileSystem;
use wasmtime::component::{Component, Type, types::ComponentItem};
use wasmtime::error::Context as _;
use wasmtime::{Engine, Result, bail, ensure, format_err};

fn scalar(ty: Type) -> Result<&'static str> {
    Ok(match ty {
        Type::Bool => "bool",
        Type::S8 => "i8",
        Type::S16 => "i16",
        Type::S32 => "i32",
        Type::S64 => "i64",
        Type::U8 => "u8",
        Type::U16 => "u16",
        Type::U32 => "u32",
        Type::U64 => "u64",
        other => bail!("unsupported coordinator interface type {other:?}"),
    })
}

fn main() -> Result<()> {
    let mut arguments = std::env::args_os().skip(1);
    let directory =
        PathBuf::from(arguments.next().context("missing workspace directory")?).canonicalize()?;
    let entry_path = directory.join(arguments.next().context("missing component entry")?);
    ensure!(arguments.next().is_none(), "unexpected argument");
    let graph = ModuleGraph::from_workspace(&mut FileSystem::new(), &directory)
        .map_err(|errors| format_err!("native module graph: {errors:?}"))?;
    let entry = graph
        .find_by_path(&entry_path)
        .context("component entry is absent")?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format_err!("native typecheck: {:?}", failure.errors))?;
    let mut selected = None;
    // Prior compilations publish imported interfaces on the typed graph.
    for contract in typed.contract_entries() {
        let compiled = starstream_to_wasm::compile_contract(&typed, contract);
        ensure!(compiled.errors.is_empty(), "{:?}", compiled.errors);
        if contract == entry {
            selected = Some(compiled);
            break;
        }
    }
    let compiled = selected.context("selected module is not a contract entry")?;
    let bytes = compiled
        .to_component()
        .map_err(|error| format_err!("{error:#}"))?;
    let mut config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let component = Component::from_binary(&engine, &bytes)?;

    let mut observations = Vec::new();
    for (name, item) in component.component_type().exports(&engine) {
        let ComponentItem::ComponentFunc(function) = item.ty else {
            continue;
        };
        if item
            .external_id
            .is_some_and(|id| id.starts_with("starstream:test:"))
        {
            continue;
        }
        let parameters = function
            .params()
            .map(|(_, ty)| scalar(ty))
            .collect::<Result<Vec<_>>>()?;
        let results = function.results().map(scalar).collect::<Result<Vec<_>>>()?;
        observations.push((name.to_owned(), parameters, results));
    }
    observations.sort();
    println!("{}", json!(observations));
    Ok(())
}
