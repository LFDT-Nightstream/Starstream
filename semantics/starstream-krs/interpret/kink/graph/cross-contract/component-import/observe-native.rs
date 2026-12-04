//! Observe selected contract imports and match each external ID to its provider bytes.

use std::{collections::BTreeMap, path::PathBuf};

use serde_json::json;
use sha2::{Digest, Sha256};
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_runtime::get_coordination_script_instance_import;
use starstream_types::{FileSystem, encode_digest};
use wasmtime::component::{Component, Type, types::ComponentItem};
use wasmtime::error::Context as _;
use wasmtime::{Engine, Result, bail, ensure, format_err};

const INTERFACE: &str = "starstream:contract/scripts";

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
        other => bail!("unsupported coordination carrier {other:?}"),
    })
}

fn signature(
    function: &wasmtime::component::types::ComponentFunc,
) -> Result<(Vec<&'static str>, Vec<&'static str>)> {
    Ok((
        function
            .params()
            .map(|(_, ty)| scalar(ty))
            .collect::<Result<_>>()?,
        function.results().map(scalar).collect::<Result<_>>()?,
    ))
}

fn main() -> Result<()> {
    let mut args = std::env::args_os().skip(1);
    let root = PathBuf::from(args.next().context("missing workspace directory")?).canonicalize()?;
    let entry_path = root.join(args.next().context("missing component entry")?);
    let provider_path = root.join(args.next().context("missing workspace peer")?);
    ensure!(args.next().is_none(), "unexpected argument");
    let graph = ModuleGraph::from_workspace(&mut FileSystem::new(), &root)
        .map_err(|errors| format_err!("native module graph: {errors:?}"))?;
    let entry = graph
        .find_by_path(&entry_path)
        .context("missing selected entry")?;
    let peer = graph
        .find_by_path(&provider_path)
        .context("missing peer entry")?;
    ensure!(entry != peer, "entries must be distinct");

    let mut config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format_err!("native typecheck: {:?}", failure.errors))?;
    let mut components = BTreeMap::new();
    // Each dependency compilation publishes its component ID for later import lowering.
    for contract in typed.contract_entries() {
        let path = if contract == entry {
            &entry_path
        } else if contract == peer {
            &provider_path
        } else {
            bail!("unexpected contract entry {contract:?}");
        };
        let compiled = starstream_to_wasm::compile_contract(&typed, contract);
        ensure!(compiled.errors.is_empty(), "{:?}", compiled.errors);
        let bytes = compiled
            .to_component()
            .map_err(|error| format_err!("{error:#}"))?;
        let id = encode_digest(&Sha256::digest(&bytes).into());
        let component = Component::from_binary(&engine, &bytes)?;
        ensure!(
            components.insert(id, (path, component)).is_none(),
            "duplicate component digest"
        );
    }
    let (_, selected) = components
        .values()
        .find(|(path, _)| *path == &entry_path)
        .context("selected entry did not produce a component")?;
    let component_ty = selected.component_type();

    let mut imports = Vec::new();
    let mut external_ids = BTreeMap::new();
    if let Some(instance) = get_coordination_script_instance_import(&engine, &component_ty) {
        for item in instance.coordination_scripts() {
            let item = item?;
            let (provider, component) = components.get(item.external_id).context(
                "coordination import external ID does not match a compiled workspace component",
            )?;
            ensure!(*provider != &entry_path, "unexpected self import");
            let provider_ty = component.component_type();
            let export = provider_ty
                .get_export(&engine, item.name)
                .context("bound provider does not export coordination script")?;
            let ComponentItem::ComponentFunc(export) = export.ty else {
                bail!("bound provider export is not a component function");
            };
            let (params, results) = signature(&item.ty)?;
            ensure!(
                (params.clone(), results.clone()) == signature(&export)?,
                "import and provider export signatures differ"
            );
            let provider = provider
                .strip_prefix(&root)
                .map_err(|error| format_err!("{error}"))?
                .to_str()
                .context("non-UTF-8 provider path")?;
            imports.push((provider, INTERFACE, item.name.to_owned(), params, results));
            external_ids.insert(item.name.to_owned(), item.external_id.to_owned());
        }
        ensure!(
            !imports.is_empty(),
            "coordination interface has no observed functions"
        );
    } else {
        ensure!(
            component_ty.get_import(&engine, INTERFACE).is_none(),
            "coordination interface exists with an unexpected type"
        );
    }
    imports.sort();
    println!(
        "{}",
        json!({ "imports": imports, "externalIds": external_ids })
    );
    Ok(())
}
