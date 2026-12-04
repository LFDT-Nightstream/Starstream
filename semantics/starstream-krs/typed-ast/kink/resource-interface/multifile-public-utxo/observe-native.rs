//! Read the declared public methods on both counter interfaces from the actual component.

use std::path::PathBuf;

use serde_json::{Value, json};
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_types::FileSystem;
use wasmtime::component::{
    Component, ResourceType, Type,
    types::{ComponentInstance, ComponentItem},
};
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
        other => bail!("unsupported explicit method carrier {other:?}"),
    })
}

fn resource(instance: &ComponentInstance, engine: &Engine) -> Result<ResourceType> {
    match instance.get_export(engine, "utxo").map(|item| item.ty) {
        Some(ComponentItem::Resource(resource)) => Ok(resource),
        _ => bail!("counter interface has no utxo resource declaration"),
    }
}

fn methods(instance: &ComponentInstance, engine: &Engine, resource: ResourceType) -> Result<Value> {
    let mut observations = serde_json::Map::new();
    for (export, member) in instance.exports(engine) {
        let Some(method) = export.strip_prefix("[method]") else {
            continue;
        };
        let name = method
            .strip_prefix("utxo.")
            .context("unexpected method owner")?;
        let ComponentItem::ComponentFunc(function) = member.ty else {
            bail!("{export} is not a component function");
        };
        let mut params = function.params();
        let (receiver, ty) = params.next().context("UTXO method has no receiver")?;
        ensure!(
            receiver == "self" && matches!(ty, Type::Borrow(owner) if owner == resource),
            "{export} must borrow the utxo resource declared by its interface"
        );
        let parameters = params
            .map(|(name, ty)| Ok(json!([name, scalar(ty)?])))
            .collect::<Result<Vec<_>>>()?;
        let results = function.results().map(scalar).collect::<Result<Vec<_>>>()?;
        observations.insert(
            name.to_owned(),
            json!({
                "receiver": { "borrow": "utxo" }, "parameters": parameters, "results": results,
            }),
        );
    }
    Ok(Value::Object(observations))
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
    let compiled = starstream_to_wasm::compile_contract(&typed, entry);
    ensure!(compiled.errors.is_empty(), "{:?}", compiled.errors);
    let bytes = compiled
        .to_component()
        .map_err(|error| format_err!("{error:#}"))?;
    let mut config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let component = Component::from_binary(&engine, &bytes)?;
    let component_ty = component.component_type();

    let imported = component_ty
        .get_import(&engine, "starstream:self/counter")
        .context("missing counter import interface")?;
    let exported = component_ty
        .get_export(&engine, "counter")
        .context("missing counter export interface")?;
    let (ComponentItem::ComponentInstance(imported), ComponentItem::ComponentInstance(exported)) =
        (imported.ty, exported.ty)
    else {
        bail!("counter import or export is not an interface");
    };
    let imported_resource = resource(&imported, &engine)?;
    let exported_resource = resource(&exported, &engine)?;
    ensure!(
        imported_resource != exported_resource,
        "counter import and export must declare distinct resource types"
    );
    println!(
        "{}",
        json!({
            "import:starstream:self/counter": methods(&imported, &engine, imported_resource)?,
            "export:counter": methods(&exported, &engine, exported_resource)?,
        })
    );
    Ok(())
}
