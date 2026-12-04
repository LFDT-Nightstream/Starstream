//! Read ordered coordinator signatures and the nominal resource targets of their handles.

use std::path::PathBuf;

use serde_json::{Value, json};
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_types::FileSystem;
use wasmtime::component::{Component, ResourceType, Type, types::ComponentItem};
use wasmtime::error::Context as _;
use wasmtime::{Engine, Result, bail, ensure, format_err};

type Resources = Vec<(ResourceType, String)>;

fn handle(resources: &Resources, resource: ResourceType, ownership: &str) -> Result<Value> {
    let owners: Vec<_> = resources
        .iter()
        .filter_map(|(ty, owner)| (*ty == resource).then_some(owner))
        .collect();
    let [owner] = owners.as_slice() else {
        bail!("handle did not resolve to a unique component resource: {owners:?}");
    };
    Ok(json!({"handle": {"owner": owner, "ownership": ownership}}))
}

fn shape(ty: Type, resources: &Resources) -> Result<Value> {
    Ok(match ty {
        Type::Bool => json!("bool"),
        Type::S8 => json!("i8"),
        Type::S16 => json!("i16"),
        Type::S32 => json!("i32"),
        Type::S64 => json!("i64"),
        Type::U8 => json!("u8"),
        Type::U16 => json!("u16"),
        Type::U32 => json!("u32"),
        Type::U64 => json!("u64"),
        Type::Record(record) => json!({"record": record.fields().map(|field|
            Ok((field.name, shape(field.ty, resources)?))).collect::<Result<Vec<_>>>()?}),
        Type::Tuple(tuple) => {
            json!({"tuple": tuple.types().map(|ty| shape(ty, resources)).collect::<Result<Vec<_>>>()?})
        }
        Type::Option(option) => json!({"option": shape(option.ty(), resources)?}),
        Type::Result(result) => json!({"result": {
           "ok": result.ok().map(|ty| shape(ty, resources)).transpose()?,
           "err": result.err().map(|ty| shape(ty, resources)).transpose()?,
        }}),
        Type::Variant(variant) => json!({"variant": variant.cases().map(|case|
            Ok((case.name, case.ty.map(|ty| shape(ty, resources)).transpose()?))).collect::<Result<Vec<_>>>()?}),
        Type::Borrow(resource) => handle(resources, resource, "borrow")?,
        Type::Own(resource) => handle(resources, resource, "own")?,
        other => bail!("unsupported coordinator component carrier {other:?}"),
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
    let ty = component.component_type();

    let mut resources = Resources::new();
    for (interface, import) in ty.imports(&engine) {
        if interface != "starstream:std/builtin" && !interface.starts_with("starstream:self/") {
            continue;
        }
        let ComponentItem::ComponentInstance(instance) = import.ty else {
            bail!("{interface} is not a component interface");
        };
        for (name, item) in instance.exports(&engine) {
            if matches!(name, "utxo" | "token")
                && let ComponentItem::Resource(resource) = item.ty
            {
                resources.push((resource, format!("{interface}::{name}")));
            }
        }
    }

    let mut observations = Vec::new();
    for (name, item) in ty.exports(&engine) {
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
            .map(|(label, ty)| Ok((label, shape(ty, &resources)?)))
            .collect::<Result<Vec<_>>>()?;
        let results = function
            .results()
            .map(|ty| shape(ty, &resources))
            .collect::<Result<Vec<_>>>()?;
        observations.push(json!({"name": name, "parameters": parameters, "results": results}));
    }
    println!("{}", json!(observations));
    Ok(())
}
