//! Observe an ordinary typed coordinator using a host-loaded token.
#[path = "runtime_common.rs"]
#[allow(dead_code)]
mod common;

use std::path::Path;

use anyhow::{Context, Result, ensure};
use common::{Ctx, ENGINE, NoopContractLookup};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_runtime::{Contract, CoordinationScriptExport, ScriptValueType, Token};
use starstream_types::FileSystem;
use wasmtime::Store;
use wasmtime::component::{Component, ResourceType, Val, types::Type};

fn signature(contract: &Contract<Ctx>, entry: &str) -> Result<CoordinationScriptExport> {
    let export = contract.get_coordination_script(entry)?;
    let mut parameters = export.ty().params();
    let parameter = parameters.next().context("missing token argument")?;
    ensure!(
        matches!(parameter, ("token", Type::Borrow(ty)) if ty == ResourceType::host::<Token>())
            && parameters.next().is_none(),
        "expected the coordinator's borrowed host token parameter"
    );
    ensure!(
        matches!(export.params(), [ScriptValueType::Token])
            && matches!(export.results(), [ScriptValueType::U64])
            && export.ty().results().eq([Type::U64]),
        "unexpected coordinator carriers"
    );
    drop(parameters);
    Ok(export)
}

async fn execute(
    provider: &Contract<Ctx>,
    caller: &Contract<Ctx>,
    cross_component: bool,
) -> Result<Value> {
    let mut store = Store::new(&ENGINE, Ctx::default());
    let owner = provider.instantiate(&mut store).await?;
    let token_export = provider.get_token("my-token")?;
    let token = owner
        .load_token(
            &mut store,
            &token_export,
            token_export.storage(),
            [("total".to_owned(), Val::S64(42))],
        )
        .await?;
    let initial = token.storage(token_export.storage()).call_get(&mut store).await?;
    ensure!(initial == [("total".to_owned(), Val::S64(42))], "unexpected initial storage");
    let handle = store.data_mut().table.push(token)?.try_into_resource_any(&mut store)?;
    ensure!(handle.ty() == ResourceType::host::<Token>(), "unexpected native token handle type");
    let (instance, export) = if cross_component {
        (caller.instantiate(&mut store).await?, signature(caller, "burn-loaded")?)
    } else {
        (owner, signature(provider, "burn-provider")?)
    };
    let mut results = [Val::Bool(false)];
    let called = instance
        .call_coordination_script(&mut store, &export, [Val::Resource(handle)], &mut results)
        .await;
    let state = store.data();
    let cleanup = json!({
        "host_resources_empty": state.table.is_empty(),
        "instance_stack_empty": state.starstream.instance_stack.is_empty(),
        "effect_stack_empty": state.starstream.effect_stack.is_empty(),
        "outputs_empty": state.outputs.is_empty(),
    });
    if let Err(error) = called {
        return Ok(json!({
            "stage": "call", "outcome": "refused-or-trapped", "diagnostic": format!("{error:#}"),
            "initial_total": 42, "cleanup": cleanup
        }));
    }
    let [Val::U64(value)] = results else {
        anyhow::bail!("expected a u64 return");
    };
    let events = state.events.iter().map(|event| {
        let [Val::U64(value)] = event.params.as_ref() else {
            anyhow::bail!("expected one u64 event argument");
        };
        Ok(json!({"abi": &*event.abi_name, "name": &*event.name, "values": [value]}))
    }).collect::<Result<Vec<_>>>()?;
    Ok(json!({
        "stage": "call", "outcome": "returned", "initial_total": 42,
        "result": { "ty": "U64", "value": value }, "events": events, "cleanup": cleanup
    }))
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let mut args = std::env::args_os().skip(1);
    let root = std::path::PathBuf::from(args.next().context("missing fixture directory")?)
        .canonicalize()?;
    let mode = args.next().context("missing probe mode")?;
    ensure!(args.next().is_none(), "unexpected extra argument");
    let graph = ModuleGraph::from_workspace(&mut FileSystem::new(), Path::new(&root))
        .map_err(|errors| anyhow::anyhow!("fixture module graph: {errors:?}"))?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| anyhow::anyhow!("fixture typecheck: {:?}", failure.errors))?;
    let compile = |entry: &str| -> Result<Vec<u8>> {
        let module = graph.find_by_path(&root.join(entry)).context("missing entry")?;
        let output = starstream_to_wasm::compile_contract(&typed, module);
        ensure!(output.errors.is_empty(), "component codegen: {:?}", output.errors);
        output.to_component().map(|bytes| bytes.to_vec())
            .map_err(|error| anyhow::anyhow!("component encoding: {error:#}"))
    };
    let provider_bytes = compile("provider.star")?;
    let caller_bytes = compile("caller.star")?;
    ensure!(provider_bytes != caller_bytes, "expected distinct compiled artifacts");
    let provider_component = Component::from_binary(&ENGINE, &provider_bytes)?;
    let caller_component = Component::from_binary(&ENGINE, &caller_bytes)?;
    ensure!(!Component::same(&provider_component, &caller_component), "expected distinct component identities");

    let provider = Contract::new(&provider_component, None, NoopContractLookup)?;
    let caller = Contract::new(&caller_component, None, NoopContractLookup)?;
    signature(&provider, "burn-provider")?;
    signature(&caller, "burn-loaded")?;
    let result = match mode.to_str() {
        Some("preflight") => {
            let mut store = Store::new(&ENGINE, Ctx::default());
            provider.instantiate(&mut store).await?;
            caller.instantiate(&mut store).await?;
            json!({"stage": "instantiated", "parameter": "borrowed-host-token", "result": "U64"})
        }
        Some("same-component") => execute(&provider, &caller, false).await?,
        Some("cross-component") => execute(&provider, &caller, true).await?,
        _ => anyhow::bail!("expected preflight, same-component or cross-component"),
    };
    println!("{}", json!({
        "provider_sha256": format!("{:x}", Sha256::digest(&provider_bytes)),
        "caller_sha256": format!("{:x}", Sha256::digest(&caller_bytes)),
        "observation": result
    }));
    Ok(())
}
