//! Read the logical event imports of the pinned single-file component.

use std::path::PathBuf;

use serde_json::{Value, json};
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
        other => bail!("unsupported event interface type {other:?}"),
    })
}

fn main() -> Result<()> {
    let path = PathBuf::from(
        std::env::args_os()
            .nth(1)
            .context("missing original source")?,
    );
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

    let mut observations = Vec::new();
    for (interface, item) in component.component_type().imports(&engine) {
        if !interface.starts_with("starstream:events/") {
            continue;
        }
        let ComponentItem::ComponentInstance(instance) = item.ty else {
            bail!("{interface} is not a component interface");
        };
        for (name, exported) in instance.exports(&engine) {
            let ComponentItem::ComponentFunc(function) = exported.ty else {
                bail!("{interface}/{name} is not an event function");
            };
            let parameters = function
                .params()
                .map(|(name, ty)| Ok(json!([name, scalar(ty)?])))
                .collect::<Result<Vec<Value>>>()?;
            let results = function.results().map(scalar).collect::<Result<Vec<_>>>()?;
            let result = match results.as_slice() {
                [] => "unit",
                [result] => result,
                _ => bail!("{interface}/{name} returned multiple results"),
            };
            observations.push(json!({
                "interface": interface, "name": name, "parameters": parameters, "result": result,
            }));
        }
    }
    println!("{}", json!(observations));
    Ok(())
}
