//! Read dynamic UTXO and effect import signatures from an original native component.

use std::{collections::BTreeMap, path::PathBuf};

use serde_json::{Value, json};
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_types::FileSystem;
use wasmtime::component::{
    Component, ResourceType, Type,
    types::{Component as ComponentType, ComponentFunc, ComponentItem},
};
use wasmtime::error::Context as _;
use wasmtime::{Engine, Result, bail, ensure, format_err};

const DYNAMIC: &str = "starstream:contract/dynamic-utxo";
const EFFECTS: &str = "starstream:effects/";
const BUILTIN: &str = "starstream:std/builtin";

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
        other => bail!("unsupported original ABI import carrier {other:?}"),
    })
}

fn builtin_utxo(ty: &ComponentType, engine: &Engine) -> Result<ResourceType> {
    let Some(import) = ty.get_import(engine, BUILTIN) else {
        bail!("missing builtin interface");
    };
    let ComponentItem::ComponentInstance(interface) = import.ty else {
        bail!("builtin import is not a component interface");
    };
    let Some(resource) = interface.get_export(engine, "utxo") else {
        bail!("missing resource on the builtin interface");
    };
    let ComponentItem::Resource(utxo) = resource.ty else {
        bail!("builtin UTXO is not a resource declaration");
    };
    Ok(utxo)
}

fn signature(function: ComponentFunc, receiver: Option<ResourceType>) -> Result<Value> {
    let mut inputs = function.params();
    let mut parameters = Vec::new();
    if let Some(builtin) = receiver {
        ensure!(
            matches!(inputs.next(), Some(("self", Type::Borrow(resource))) if resource == builtin),
            "dynamic UTXO method must borrow the resource declared by the builtin interface"
        );
        parameters.push(json!(["self", {"borrow": "starstream:std/builtin::utxo"}]));
    }
    for (label, ty) in inputs {
        parameters.push(json!([label, scalar(ty)?]));
    }
    let results = function.results().map(scalar).collect::<Result<Vec<_>>>()?;
    Ok(json!({ "parameters": parameters, "results": results }))
}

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
    let ty = component.component_type();
    let mut imports = BTreeMap::new();

    for (name, item) in ty.imports(&engine) {
        let receiver = if name == DYNAMIC {
            Some(builtin_utxo(&ty, &engine)?)
        } else if name.starts_with(EFFECTS) {
            None
        } else {
            continue;
        };
        let ComponentItem::ComponentInstance(interface) = item.ty else {
            bail!("{name} is not a component interface");
        };
        if let Some(builtin) = receiver {
            let alias = interface
                .get_export(&engine, "s-utxo")
                .context("missing dynamic interface UTXO alias")?;
            ensure!(
                matches!(alias.ty, ComponentItem::Resource(resource) if resource == builtin),
                "dynamic UTXO alias must name the builtin resource"
            );
        }
        let mut members = BTreeMap::new();
        for (member, item) in interface.exports(&engine) {
            if receiver.is_some() && member == "s-utxo" {
                continue;
            }
            let ComponentItem::ComponentFunc(function) = item.ty else {
                bail!("{name}/{member} is not a function");
            };
            members.insert(member.to_owned(), signature(function, receiver)?);
        }
        imports.insert(name.to_owned(), members);
    }
    println!("{}", json!(imports));
    Ok(())
}
