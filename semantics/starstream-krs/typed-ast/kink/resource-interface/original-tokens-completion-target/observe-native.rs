//! Compare token callback signatures at the component boundary, preserving typed storage.

use std::{collections::BTreeMap, path::PathBuf};

use serde_json::{Value, json};
use starstream_compiler::{ModuleGraph, typecheck::TypedModuleContents, typecheck_modules};
use starstream_to_wasm::to_kebab_case;
use starstream_types::{
    FileSystem, FunctionExport, Type as StarType, TypedDefinition, TypedTokenPart,
};
use wasmtime::component::{
    Component, ResourceType, Type,
    types::{ComponentInstance, ComponentItem},
};
use wasmtime::error::Context as _;
use wasmtime::{Engine, Result, bail, ensure, format_err};

fn instance(item: ComponentItem) -> Result<ComponentInstance> {
    match item {
        ComponentItem::ComponentInstance(instance) => Ok(instance),
        _ => bail!("expected a component interface"),
    }
}

fn resource(interface: &ComponentInstance, engine: &Engine, name: &str) -> Result<ResourceType> {
    match interface.get_export(engine, name).map(|item| item.ty) {
        Some(ComponentItem::Resource(resource)) => Ok(resource),
        _ => bail!("missing interface resource {name}"),
    }
}

fn carrier(ty: Type, builtin_utxo: ResourceType) -> Result<&'static str> {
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
        Type::Borrow(resource) if resource == builtin_utxo => "utxo",
        other => bail!("unsupported explicit component carrier {other:?}"),
    })
}

fn members(
    interface: &ComponentInstance,
    engine: &Engine,
    owner: ResourceType,
    builtin_utxo: ResourceType,
    roles: &BTreeMap<String, (&str, &str)>,
    burn_receiver: &str,
) -> Result<BTreeMap<String, Value>> {
    let mut members = BTreeMap::new();
    for (external, item) in interface.exports(engine) {
        let member = external
            .strip_prefix("[static]token.")
            .or_else(|| external.strip_prefix("[method]token."));
        let Some(member) = member else {
            continue;
        };
        let &(source_name, role) = roles
            .get(member)
            .context("component member has no source callback")?;
        let ComponentItem::ComponentFunc(function) = item.ty else {
            bail!("token member {external} is not a component function");
        };
        let mut params = function.params();
        let results = function.results().collect::<Vec<_>>();
        let expected_prefix = if matches!(role, "mint" | "burn") {
            "[static]token."
        } else {
            "[method]token."
        };
        ensure!(
            external.starts_with(expected_prefix),
            "wrong component member kind"
        );
        match role {
            "mint" => ensure!(
                matches!(results.as_slice(), [Type::Own(resource)] if *resource == owner),
                "mint must return its interface's owned token"
            ),
            "burn" => ensure!(
                matches!(params.next(), Some((label, Type::Own(resource)))
                if label == burn_receiver && resource == owner),
                "burn must consume its interface's owned token"
            ),
            "attach" | "detach" => ensure!(
                matches!(params.next(), Some(("self", Type::Borrow(resource)))
                if resource == owner),
                "callback must borrow its interface's token"
            ),
            _ => bail!("unexpected role {role}"),
        }
        let parameters = params
            .map(|(label, ty)| Ok((label.to_owned(), carrier(ty, builtin_utxo)?)))
            .collect::<Result<Vec<_>>>()?;
        let results = if role == "mint" {
            vec!["owner"]
        } else {
            results
                .into_iter()
                .map(|ty| carrier(ty, builtin_utxo))
                .collect::<Result<Vec<_>>>()?
        };
        members.insert(
            source_name.to_owned(),
            json!({ "role": role, "parameters": parameters, "results": results }),
        );
    }
    ensure!(
        members.len() == roles.len(),
        "missing component callback members"
    );
    Ok(members)
}

fn main() -> Result<()> {
    let file = PathBuf::from(
        std::env::args_os()
            .nth(1)
            .context("missing original token source")?,
    )
    .canonicalize()?;
    let (graph, entry) = ModuleGraph::from_entry(&mut FileSystem::new(), &file)
        .map_err(|errors| format_err!("native module graph: {errors:?}"))?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format_err!("native typecheck: {:?}", failure.errors))?;
    let TypedModuleContents::Starstream(program) = &typed.module(entry).contents else {
        bail!("selected entry has no checked source");
    };
    let tokens = program
        .definitions
        .iter()
        .filter_map(|definition| {
            if let TypedDefinition::Token(token) = definition {
                Some(token)
            } else {
                None
            }
        })
        .collect::<Vec<_>>();
    let [token] = tokens.as_slice() else {
        bail!("expected one checked token declaration");
    };
    let name = to_kebab_case(token.name.as_str());
    let mut roles = BTreeMap::new();
    let mut declared_storage = Vec::new();
    for part in &token.parts {
        match part {
            TypedTokenPart::Function(function) => {
                let role = match function.export {
                    Some(FunctionExport::TokenMint) => "mint",
                    Some(FunctionExport::TokenBurn) => "burn",
                    _ => continue,
                };
                let source_name = function.name.as_str();
                roles.insert(to_kebab_case(source_name), (source_name, role));
            }
            TypedTokenPart::AbiImpl { abi, parts, .. } => {
                ensure!(
                    abi.name.as_str() == "Token",
                    "expected builtin Token callback implementation"
                );
                for callback in parts {
                    let role = callback.name.as_str();
                    ensure!(
                        matches!(role, "attach" | "detach"),
                        "unknown Token callback {role}"
                    );
                    roles.insert(to_kebab_case(role), (role, role));
                }
            }
            TypedTokenPart::Storage(fields) => {
                for field in fields {
                    ensure!(
                        matches!(&field.ty, StarType::Int(_)),
                        "unsupported declared storage type"
                    );
                    declared_storage.push((
                        field.name.as_str(),
                        field.ty.to_string(),
                        field.indexed,
                    ));
                }
            }
        }
    }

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
    let path = format!("starstream:self/{name}");
    let import = instance(
        ty.get_import(&engine, &path)
            .context("missing token import")?
            .ty,
    )?;
    let export = instance(
        ty.get_export(&engine, &name)
            .context("missing token export")?
            .ty,
    )?;
    let builtin = instance(
        ty.get_import(&engine, "starstream:std/builtin")
            .context("missing builtin interface")?
            .ty,
    )?;
    let imported = resource(&import, &engine, "token")?;
    let exported = resource(&export, &engine, "token")?;
    let root_utxo = resource(&builtin, &engine, "utxo")?;
    let root_token = resource(&builtin, &engine, "token")?;
    ensure!(
        imported != exported && imported != root_token && exported != root_token,
        "component token resources must remain nominally distinct"
    );
    let expected = members(&import, &engine, imported, root_utxo, &roles, "self")?;
    let actual = members(&export, &engine, exported, root_utxo, &roles, "this")?;
    ensure!(
        expected == actual,
        "import and export callback signatures differ"
    );

    let storage = export
        .get_export(&engine, "storage")
        .context("missing lowered token storage record")?;
    let ComponentItem::Type(Type::Record(storage)) = storage.ty else {
        bail!("wrong storage carrier");
    };
    let physical_storage = storage
        .fields()
        .map(|field| Ok((field.name.to_owned(), carrier(field.ty, root_utxo)?)))
        .collect::<Result<Vec<_>>>()?;
    let declared_widths = declared_storage
        .iter()
        .map(|(name, ty, _)| {
            let lowered = match ty.as_str() {
                "i32" | "u32" => "i32",
                "i64" | "u64" => "i64",
                _ => bail!("unsupported declared storage width {ty}"),
            };
            Ok((to_kebab_case(name), lowered))
        })
        .collect::<Result<Vec<_>>>()?;
    ensure!(
        declared_widths == physical_storage,
        "lowered field names or widths differ from checked declaration"
    );

    let transport = |interface: &ComponentInstance, member: &str| {
        interface.get_export(&engine, member).is_some()
    };
    let native = json!({
        "import_interface": path, "export_interface": name, "physical_storage": physical_storage,
        "upcast": transport(&import, "upcast"),
        "get_storage": transport(&export, "get-storage"), "set_storage": transport(&export, "set-storage"),
        "burn_receiver_labels": roles.values().any(|&(_, role)| role == "burn").then_some(["self", "this"]),
    });
    let owner = [
        file.file_name()
            .and_then(|name| name.to_str())
            .context("missing file name")?,
        token.name.as_str(),
    ];
    println!(
        "{}",
        json!({
            "semantic": { "owner": owner, "callbacks": actual, "declared_storage": declared_storage },
            "native": native
        })
    );
    Ok(())
}
