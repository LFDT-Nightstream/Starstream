use anyhow::{Context, ensure};
use bytes::Bytes;
use serde_json::json;
use sha2::{Digest, Sha256};
use starstream_ledger::client::runtime::{Client, Ctx, call_coordination_script, compile_contract};
use starstream_ledger::{TransactionInput, TransactionOutput, encode_digest};
use std::{
    collections::HashMap,
    io::{self, Read},
    sync::Mutex,
};
use wasmtime::component::{
    Component, ResourceType,
    types::{ComponentInstance, ComponentItem, Type},
};
use wasmtime::{Engine, Store};
use wasmtime_wizer::Wizer;

#[allow(dead_code)]
#[path = "/PINNED/starstream-runtime/tests/common/mod.rs"]
mod runtime_common;

struct Lookup {
    digest: [u8; 32],
    provider: Bytes,
    requested: Mutex<Vec<[u8; 32]>>,
}
impl Client for Lookup {
    async fn get_contract(&self, digest: [u8; 32]) -> anyhow::Result<Bytes> {
        self.requested.lock().unwrap().push(digest);
        ensure!(digest == self.digest, "unexpected contract digest");
        Ok(self.provider.clone())
    }
    async fn get_input_utxo(&self, input: &TransactionInput) -> anyhow::Result<TransactionOutput> {
        anyhow::bail!("unexpected input lookup: {input:?}")
    }
}

fn interface_members(
    engine: &Engine,
    interface: &ComponentInstance,
    wanted_context: Option<ResourceType>,
) -> anyhow::Result<serde_json::Value> {
    let resource = |name: &str| -> anyhow::Result<ResourceType> {
        let item = interface
            .get_export(engine, name)
            .context("resource export missing")?;
        let ComponentItem::Resource(ty) = item.ty else {
            anyhow::bail!("expected resource export {name}")
        };
        Ok(ty)
    };
    let utxo = resource("utxo")?;
    let mut members = std::collections::BTreeMap::new();
    for (name, item) in interface.exports(engine) {
        if !name.starts_with("[static]utxo.") && !name.starts_with("[method]utxo.") {
            continue;
        }
        let ComponentItem::ComponentFunc(function) = item.ty else {
            anyhow::bail!("expected function {name}")
        };
        let translate = |ty: Type| -> anyhow::Result<&'static str> {
            Ok(match ty {
                Type::U64 => "u64",
                Type::Own(ty) if ty == utxo => "own<utxo>",
                Type::Borrow(ty) if ty == utxo => "borrow<utxo>",
                Type::Own(ty) if Some(ty) == wanted_context => "own<utxo-context>",
                ty => anyhow::bail!("unsupported {name} ABI type {ty:?}"),
            })
        };
        let parameters = function
            .params()
            .map(|(_, ty)| translate(ty))
            .collect::<anyhow::Result<Vec<_>>>()?;
        let results = function
            .results()
            .map(translate)
            .collect::<anyhow::Result<Vec<_>>>()?;
        members.insert(
            name,
            json!({ "parameters": parameters, "results": results, "async": function.async_() }),
        );
    }
    Ok(json!(members))
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> anyhow::Result<()> {
    let mut args = std::env::args_os().skip(1);
    let directory = args.next();
    let detailed = args
        .next()
        .is_some_and(|value| value == "--linked-observation");
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    let provider = Bytes::from(runtime_common::compile_contract(&source)?);
    let digest = Sha256::digest(&provider).into();
    let rewritten = wasmprinter::print_bytes(&provider)?
        .replace(
            "starstream:self/score-progress",
            "starstream:utxo/score-progress",
        )
        .replacen(
            "(import \"starstream:utxo/score-progress\" (instance",
            &format!(
                "(import \"starstream:utxo/score-progress\" (external-id \"{}\") (instance",
                encode_digest(&digest).to_uppercase()
            ),
            1,
        );
    let consumer = wat::parse_str(rewritten)?;
    let mut config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let wizer = Wizer::new();
    let component = Component::from_binary(&engine, &consumer)?;
    let component_type = component.component_type();
    let ins = starstream_runtime::utxo_imports(&engine, &component_type)
        .collect::<wasmtime::Result<Vec<_>>>()?;
    let [import] = ins.as_slice() else {
        anyhow::bail!("expected one external resource import")
    };
    let members = if detailed {
        let consumer_members = interface_members(&engine, &import.ty, None)?;
        let compiled_provider = Component::from_binary(&engine, &provider)?;
        let provider_type = compiled_provider.component_type();
        let exported = provider_type
            .get_export(&engine, import.name)
            .context("missing provider instance")?;
        let ComponentItem::ComponentInstance(exported) = exported.ty else {
            anyhow::bail!("provider export is not an instance");
        };
        let context = provider_type
            .get_import(&engine, "starstream:std/utxo-context")
            .context("missing context import")?;
        let ComponentItem::ComponentInstance(context) = context.ty else {
            anyhow::bail!("expected context instance")
        };
        let resource = context
            .get_export(&engine, "utxo-context")
            .context("missing context resource")?;
        let ComponentItem::Resource(context) = resource.ty else {
            anyhow::bail!("expected context resource")
        };
        let provider_members = interface_members(&engine, &exported, Some(context))?;
        let external_digest = starstream_ledger::parse_digest(import.external_id)?;
        ensure!(external_digest == digest);
        Some((consumer_members, provider_members))
    } else {
        None
    };
    let client = Lookup {
        digest,
        provider,
        requested: Mutex::new(vec![]),
    };
    let mut imports = HashMap::new();
    let contract =
        compile_contract(&client, &engine, &wizer, &consumer, None, &mut imports).await?;
    ensure!(imports.contains_key(&digest));
    let export = contract.get_coordination_script("example")?;
    let (transaction, execution) = call_coordination_script(
        &mut Store::new(&engine, Ctx::default()),
        &client,
        &wizer,
        &contract,
        &consumer,
        &export,
        &mut imports,
        vec![],
        &mut [],
        &mut vec![],
        None,
    )
    .await?;
    let execution = execution?.execution;
    let output = transaction
        .outputs
        .first()
        .context("expected external Score output")?;
    let mut observed = json!({
        "import": {"package": "starstream:utxo", "instance": import.name, "external_id": import.external_id},
        "provider_digest": hex::encode(digest), "provider_bytes": client.provider.len(),
        "lookup_digests": client.requested.lock().unwrap().iter().map(hex::encode).collect::<Vec<_>>(),
        "input_count": transaction.inputs.len(), "output_count": transaction.outputs.len(),
        "output_digest": hex::encode(output.contract), "output_instance": output.instance,
        "trace_lengths": execution.traces.iter().map(|trace| trace.0.len()).collect::<Vec<_>>(),
    });
    if let Some((consumer_members, provider_members)) = members {
        observed["source_digest"] = json!(hex::encode(Sha256::digest(source.as_bytes())));
        observed["consumer_digest"] = json!(hex::encode(Sha256::digest(&consumer)));
        observed["consumer_members"] = consumer_members;
        observed["provider_members"] = provider_members;
        observed["output_storage"] = json!(hex::encode(&output.storage));
        observed["trace"] = json!(execution.traces);
    }
    println!("{observed}");
    if let Some(directory) = directory {
        let directory = std::path::Path::new(&directory);
        std::fs::write(directory.join("provider.wasm"), &client.provider)?;
        std::fs::write(directory.join("consumer.wasm"), consumer)?;
    }
    Ok(())
}
