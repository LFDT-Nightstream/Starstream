//! Compare logical native component UTXO exports using their actual resource identities.

use std::{collections::BTreeMap, path::PathBuf};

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
        other => bail!("unexpected UTXO parameter or result carrier {other:?}"),
    })
}

fn resource(interface: &ComponentInstance, engine: &Engine, name: &str) -> Option<ResourceType> {
    let ComponentItem::Resource(resource) = interface.get_export(engine, name)?.ty else {
        return None;
    };
    Some(resource)
}

fn members(
    interface: &ComponentInstance,
    engine: &Engine,
    owner: ResourceType,
    context: Option<ResourceType>,
) -> Result<BTreeMap<String, Value>> {
    let mut observations = BTreeMap::new();
    for (name, item) in interface.exports(engine) {
        let (name, constructor) = if let Some(name) = name.strip_prefix("[static]utxo.") {
            (name, true)
        } else if let Some(name) = name.strip_prefix("[method]utxo.") {
            (name, false)
        } else {
            continue;
        };
        let ComponentItem::ComponentFunc(function) = item.ty else {
            bail!("{name} is not a component function");
        };
        let mut parameters = function.params();
        let results = if constructor {
            if let Some(context) = context {
                ensure!(
                    matches!(parameters.next(), Some(("utxo-context", Type::Own(ty))) if ty == context),
                    "exported constructor context has the wrong resource identity"
                );
            }
            ensure!(
                matches!(function.results().collect::<Vec<_>>().as_slice(),
                    [Type::Own(ty)] if *ty == owner),
                "constructor result does not own the declared UTXO"
            );
            vec!["owner"]
        } else {
            ensure!(
                matches!(parameters.next(), Some(("self", Type::Borrow(ty))) if ty == owner),
                "method does not borrow the declared UTXO"
            );
            function.results().map(scalar).collect::<Result<Vec<_>>>()?
        };
        let parameters = parameters
            .map(|(name, ty)| Ok((name, scalar(ty)?)))
            .collect::<Result<Vec<_>>>()?;
        let role = if constructor { "constructor" } else { "method" };
        ensure!(
            observations
                .insert(
                    name.to_owned(),
                    json!({ "role": role, "parameters": parameters, "results": results })
                )
                .is_none(),
            "duplicate resource member {name}"
        );
    }
    Ok(observations)
}

fn main() -> Result<()> {
    let mut args = std::env::args_os().skip(1);
    let path = PathBuf::from(args.next().context("missing source path")?);
    ensure!(args.next().is_none(), "unexpected argument");
    let (graph, main) = ModuleGraph::from_entry(&mut FileSystem::new(), &path)
        .map_err(|errors| format_err!("native module graph: {errors:?}"))?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format_err!("native typecheck: {:?}", failure.errors))?;
    let compiled = starstream_to_wasm::compile_contract(&typed, main);
    ensure!(compiled.errors.is_empty(), "{:?}", compiled.errors);
    let bytes = compiled
        .to_component()
        .map_err(|error| format_err!("{error:#}"))?;
    let mut config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let component = Component::from_binary(&engine, &bytes)?;
    let ty = component.component_type();
    let mut interfaces = BTreeMap::new();

    for (name, item) in ty.exports(&engine) {
        let ComponentItem::ComponentInstance(exported) = item.ty else {
            continue;
        };
        let Some(export_owner) = resource(&exported, &engine, "utxo") else {
            continue;
        };
        let import_name = format!("starstream:self/{name}");
        let imported = ty
            .get_import(&engine, &import_name)
            .context("local UTXO import")?;
        let ComponentItem::ComponentInstance(imported) = imported.ty else {
            bail!("{import_name} is not a component interface");
        };
        let import_owner = resource(&imported, &engine, "utxo").context("imported UTXO")?;
        ensure!(
            import_owner != export_owner,
            "local resource identities must differ"
        );
        let context = ty
            .get_import(&engine, "starstream:std/utxo-context")
            .context("UTXO context import")?;
        let ComponentItem::ComponentInstance(context) = context.ty else {
            bail!("the context import is not a component interface");
        };
        let context =
            resource(&context, &engine, "utxo-context").context("UTXO context resource")?;
        let exports = members(&exported, &engine, export_owner, Some(context))?;
        let imports = members(&imported, &engine, import_owner, None)?;
        ensure!(
            imports
                .iter()
                .all(|(method, signature)| exports.get(method) == Some(signature)),
            "a local UTXO import differs from its corresponding export"
        );
        interfaces.insert(
            name.to_owned(),
            json!({ "exports": exports, "imports": imports }),
        );
    }

    println!("{}", json!(interfaces));
    Ok(())
}
