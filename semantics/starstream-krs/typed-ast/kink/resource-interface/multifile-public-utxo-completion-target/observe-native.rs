//! Observe the original constructor pair and separate declared from lowered storage.

use std::{collections::BTreeMap, path::PathBuf};

use serde_json::json;
use starstream_compiler::{ModuleGraph, typecheck::TypedModuleContents, typecheck_modules};
use starstream_types::{
    FileSystem, FunctionExport, Type as StarType, TypedDefinition, TypedUtxoPart,
};
use wasmtime::component::{
    Component, ResourceType, Type,
    types::{ComponentFunc, ComponentInstance, ComponentItem},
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
        other => bail!("unsupported Wasmtime carrier {other:?}"),
    })
}

fn instance(item: ComponentItem) -> Result<ComponentInstance> {
    match item {
        ComponentItem::ComponentInstance(ty) => Ok(ty),
        _ => bail!("expected a component interface"),
    }
}

fn resource(interface: &ComponentInstance, engine: &Engine, name: &str) -> Result<ResourceType> {
    match interface.get_export(engine, name).map(|item| item.ty) {
        Some(ComponentItem::Resource(resource)) => Ok(resource),
        _ => bail!("missing interface resource {name}"),
    }
}

fn function(interface: &ComponentInstance, engine: &Engine, name: &str) -> Result<ComponentFunc> {
    match interface.get_export(engine, name).map(|item| item.ty) {
        Some(ComponentItem::ComponentFunc(function)) => Ok(function),
        _ => bail!("missing interface function {name}"),
    }
}

fn constructors(
    interface: &ComponentInstance,
    engine: &Engine,
    owner: ResourceType,
    context: Option<ResourceType>,
) -> Result<BTreeMap<String, Vec<(&'static str, String)>>> {
    let mut constructors = BTreeMap::new();
    for (name, item) in interface.exports(engine) {
        let Some(name) = name.strip_prefix("[static]utxo.") else {
            continue;
        };
        let ComponentItem::ComponentFunc(function) = item.ty else {
            bail!("static member must be a component function");
        };
        let mut parameters = function.params();
        if let Some(context) = context {
            let (name, ty) = parameters
                .next()
                .context("missing constructor context parameter")?;
            ensure!(
                name == "utxo-context" && matches!(ty, Type::Own(resource) if resource == context),
                "exported constructor must take an owned standard context handle first"
            );
        }
        ensure!(
            matches!(function.results().collect::<Vec<_>>().as_slice(),
                [Type::Own(result)] if *result == owner),
            "constructor must return the owned resource declared by its own interface"
        );
        let parameters = parameters
            .map(|(name, ty)| Ok((scalar(ty)?, name.to_owned())))
            .collect::<Result<_>>()?;
        constructors.insert(name.to_owned(), parameters);
    }
    Ok(constructors)
}

fn main() -> Result<()> {
    let mut args = std::env::args_os().skip(1);
    let root = PathBuf::from(args.next().context("missing workspace directory")?).canonicalize()?;
    let entry_path = root.join(args.next().context("missing component entry")?);
    let provider_path = root.join(args.next().context("missing resource source")?);
    ensure!(args.next().is_none(), "unexpected argument");
    let graph = ModuleGraph::from_workspace(&mut FileSystem::new(), &root)
        .map_err(|errors| format_err!("native module graph: {errors:?}"))?;
    let entry = graph.find_by_path(&entry_path).context("missing entry")?;
    let provider = graph
        .find_by_path(&provider_path)
        .context("missing provider")?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format_err!("native typecheck: {:?}", failure.errors))?;
    let TypedModuleContents::Starstream(provider_program) = &typed.module(provider).contents else {
        bail!("resource provider has no checked source definitions");
    };
    let resources = provider_program
        .definitions
        .iter()
        .filter_map(|definition| {
            if let TypedDefinition::Utxo(utxo) = definition {
                Some(utxo)
            } else {
                None
            }
        })
        .collect::<Vec<_>>();
    let [utxo] = resources.as_slice() else {
        bail!("expected one checked UTXO declaration");
    };
    let source_name = utxo.name.as_str();
    ensure!(
        source_name.chars().all(|c| c.is_ascii_alphabetic()),
        "unexpected resource spelling"
    );
    let name = source_name.to_ascii_lowercase();
    let module = provider_path
        .strip_prefix(&root)
        .map_err(|error| format_err!("{error}"))?
        .to_str()
        .context("non-UTF-8 resource source path")?;
    let TypedModuleContents::Starstream(entry_program) = &typed.module(entry).contents else {
        bail!("selected entry has no checked source");
    };
    ensure!(
        entry_program.definitions.iter().any(|definition| {
            matches!(definition, TypedDefinition::Import(import) if import.module == Some(provider)
            && import.items.iter().any(|item| matches!(&item.ty, StarType::Utxo(imported)
                if std::sync::Arc::ptr_eq(imported, &utxo.ty))))
        }),
        "selected module does not import this checked UTXO"
    );

    let declared = utxo
        .parts
        .iter()
        .filter_map(|part| {
            if let TypedUtxoPart::Storage(fields) = part {
                Some(fields)
            } else {
                None
            }
        })
        .flatten()
        .collect::<Vec<_>>();
    ensure!(
        declared.is_empty(),
        "exact Counter fixture must have no declared storage; it cannot compare storage field types"
    );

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

    let import_name = format!("starstream:self/{name}");
    let imported = instance(
        ty.get_import(&engine, &import_name)
            .context("missing resource import")?
            .ty,
    )?;
    let exported = instance(
        ty.get_export(&engine, &name)
            .context("missing resource export")?
            .ty,
    )?;
    let builtin = instance(
        ty.get_import(&engine, "starstream:std/builtin")
            .context("missing builtin interface")?
            .ty,
    )?;
    let context = instance(
        ty.get_import(&engine, "starstream:std/utxo-context")
            .context("missing context interface")?
            .ty,
    )?;
    let import_resource = resource(&imported, &engine, "utxo")?;
    let export_resource = resource(&exported, &engine, "utxo")?;
    let builtin_resource = resource(&builtin, &engine, "utxo")?;
    let context_resource = resource(&context, &engine, "utxo-context")?;
    ensure!(
        import_resource != export_resource
            && import_resource != builtin_resource
            && export_resource != builtin_resource,
        "resource identities must remain distinct"
    );

    let imported_constructors = constructors(&imported, &engine, import_resource, None)?;
    let exported_constructors =
        constructors(&exported, &engine, export_resource, Some(context_resource))?;
    ensure!(
        imported_constructors == exported_constructors,
        "logical constructor pairs differ"
    );
    let source_constructors = utxo
        .parts
        .iter()
        .filter_map(|part| match part {
            TypedUtxoPart::Function(function)
                if function.export == Some(FunctionExport::UtxoMain) =>
            {
                Some((function.name.as_str(), function.ty.params.len()))
            }
            _ => None,
        })
        .collect::<BTreeMap<_, _>>();
    ensure!(source_constructors.len() == imported_constructors.len()
        && imported_constructors.iter().all(|(name, params)| source_constructors.get(name.as_str()) == Some(&params.len())),
        "component constructors do not match the checked source definitions");

    let adapter = function(&imported, &engine, "upcast")?;
    ensure!(
        matches!(adapter.params().collect::<Vec<_>>().as_slice(),
        [("self", Type::Borrow(from))] if *from == import_resource),
        "invalid native upcast input"
    );
    ensure!(
        matches!(adapter.results().collect::<Vec<_>>().as_slice(),
        [Type::Own(to)] if *to == builtin_resource),
        "invalid native upcast result"
    );
    let storage = exported
        .get_export(&engine, "storage")
        .context("missing lowered storage record")?;
    let ComponentItem::Type(Type::Record(storage)) = storage.ty else {
        bail!("unexpected storage carrier");
    };
    let lowered_storage = storage
        .fields()
        .map(|field| Ok(json!([field.name, scalar(field.ty)?])))
        .collect::<Result<Vec<_>>>()?;

    let owner = [module, source_name];
    let declared_storage: Vec<_> = declared.iter().map(|field| field.name.as_str()).collect();
    let constructors = imported_constructors
        .into_iter()
        .map(|(name, parameters)| {
            let explicit = parameters
                .into_iter()
                .map(|(ty, name)| (name, ty))
                .collect::<Vec<_>>();
            json!({ "name": name, "parameters": explicit, "owner": owner })
        })
        .collect::<Vec<_>>();

    println!(
        "{}",
        json!({
            "semantic": { "owner": owner, "constructors": constructors, "declared_storage": declared_storage },
            "native": {
                "import_interface": import_name, "export_interface": name, "storage_fields": lowered_storage,
                "upcast": { "borrow": import_name, "own": "starstream:std/builtin::utxo" },
                "export_constructor_context": "own<starstream:std/utxo-context::utxo-context>"
            }
        })
    );
    Ok(())
}
