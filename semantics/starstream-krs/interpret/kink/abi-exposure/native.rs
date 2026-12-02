//! Observe ordered method registration in the pinned Wasmtime runtime test host.
use std::collections::HashMap;
use std::path::Path;
use std::sync::{Arc, Mutex};

#[allow(dead_code)]
mod runtime_common;

use runtime_common::{Ctx, ENGINE, NoopContractLookup, UtxoCtx, method_hash};
use starstream_compiler::{ModuleGraph, TypecheckOptions, typecheck_modules};
use starstream_runtime::Contract;
use starstream_types::FileSystem;
use wasmtime::component::{Component, Val};
use wasmtime::{Store, format_err as error};

async fn observe(root: &Path, calls: &[String]) -> wasmtime::Result<Vec<Vec<String>>> {
    let root = root.canonicalize()?;
    let mut files = FileSystem::new();
    let graph = ModuleGraph::from_workspace(&mut files, &root)
        .map_err(|errors| error!("native source graph: {errors:?}"))?;
    let checked = typecheck_modules(&graph, TypecheckOptions::default())
        .map_err(|errors| error!("native typecheck: {errors:?}"))?;
    let entries = checked.contract_entries().collect::<Vec<_>>();
    let [entry] = entries.as_slice() else {
        return Err(error!("expected one workspace contract"));
    };
    let compiled = starstream_to_wasm::compile_contract(&checked, *entry);
    if !compiled.errors.is_empty() {
        return Err(error!("native compilation: {:?}", compiled.errors));
    }
    let wasm = compiled
        .to_component()
        .map_err(|error| error!("{error:?}"))?;
    let component = Component::from_binary(&ENGINE, &wasm)?;
    let contract = Contract::<Ctx>::new(&component, None, NoopContractLookup)?;
    let resource = contract.get_utxo("holder")?;
    let constructor = contract.get_utxo_main(&resource, "[static]utxo.new")?;
    let mut names = HashMap::new();
    for (export, method) in contract.utxo_methods(&resource) {
        method?;
        let source_name = export
            .strip_prefix("[method]utxo.")
            .ok_or_else(|| error!("unexpected method export {export}"))?
            .replace('-', "_");
        if names
            .insert(method_hash(&source_name), source_name)
            .is_some()
        {
            return Err(error!("ambiguous method export {export}"));
        }
    }

    let mut store = Store::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    let context = Arc::new(Mutex::new(UtxoCtx::default()));
    let handle = store
        .data_mut()
        .table
        .push(Arc::clone(&context))?
        .try_into_resource_any(&mut store)?;
    let utxo = instance
        .call_utxo_main(
            &mut store,
            &resource,
            &constructor,
            context,
            [Val::Resource(handle)],
        )
        .await?;
    let phase = || {
        let context = utxo.context().lock().unwrap();
        if context.dropped {
            return Err(error!("expected a suspended resource"));
        }
        context
            .methods
            .iter()
            .map(|hash| {
                names
                    .get(hash)
                    .cloned()
                    .ok_or_else(|| error!("unknown registered method {hash:?}"))
            })
            .collect::<wasmtime::Result<Vec<_>>>()
    };
    let mut phases = vec![phase()?];
    for call in calls {
        let name = call.replace('_', "-");
        let method = contract.get_utxo_method(&resource, &format!("[method]utxo.{name}"))?;
        utxo.call_method(&mut store, &method, [Val::Resource(utxo.resource())], [])
            .await?;
        phases.push(phase()?);
    }
    Ok(phases)
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> wasmtime::Result<()> {
    let mut args = std::env::args().skip(1);
    let directory = args
        .next()
        .ok_or_else(|| error!("expected the workspace directory"))?;
    let phases = observe(Path::new(&directory), &args.collect::<Vec<_>>()).await?;
    println!("{}", serde_json::to_string(&phases)?);
    Ok(())
}
