//! Observe the original non-proving ledger coordination calls for Score.

use std::collections::HashMap;
use std::io;

use anyhow::{Context, ensure};
use bytes::Bytes;
use serde_json::{Value, json};
use starstream_ledger::client::runtime::{Client, Ctx, call_coordination_script, compile_contract};
use starstream_ledger::wrpc::unpack_val;
use starstream_ledger::{TransactionInput, TransactionOutput};
use wasmtime::component::{Type, Val};
use wasmtime::{Engine, Store};
use wasmtime_wizer::Wizer;

#[allow(dead_code)]
#[path = "/PINNED/starstream-runtime/tests/common/mod.rs"]
mod runtime_common;

struct ScoreInput(Option<TransactionOutput>);

impl Client for ScoreInput {
    async fn get_contract(&self, _: [u8; 32]) -> anyhow::Result<Bytes> {
        anyhow::bail!("the local Score fixture imports no contract")
    }

    async fn get_input_utxo(&self, input: &TransactionInput) -> anyhow::Result<TransactionOutput> {
        ensure!(input.index == 0, "unexpected input index");
        self.0.clone().context("unexpected input lookup")
    }
}

async fn observe(source: &str, restore: bool) -> anyhow::Result<Value> {
    let wasm = runtime_common::compile_contract(source)?;
    let mut config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let wizer = Wizer::new();
    let mut imports = HashMap::new();
    let contract = compile_contract(
        &ScoreInput(None),
        &engine,
        &wizer,
        &wasm,
        None,
        &mut imports,
    )
    .await?;
    let example = contract.get_coordination_script("example")?;
    let (created, execution) = call_coordination_script(
        &mut Store::new(&engine, Ctx::default()),
        &ScoreInput(None),
        &wizer,
        &contract,
        &wasm,
        &example,
        &mut imports,
        vec![],
        &mut [],
        &mut vec![],
        None,
    )
    .await?;
    let creation = json!({
        "inputs": created.inputs.len(), "outputs": created.outputs.len(),
        "instance_traces": execution?.execution.traces.len(),
    });
    if !restore {
        return Ok(json!({"creation": creation}));
    }

    let [original] = created.outputs.as_slice() else {
        anyhow::bail!("expected one original Score output")
    };
    let reference = TransactionInput::new([0; 32], 0);
    let client = ScoreInput(Some(original.clone()));
    let update = contract.get_coordination_script("update")?;
    let (updated, execution) = call_coordination_script(
        &mut Store::new(&engine, Ctx::default()),
        &client,
        &wizer,
        &contract,
        &wasm,
        &update,
        &mut imports,
        vec![reference.clone().into()],
        &mut [],
        &mut vec![],
        None,
    )
    .await?;
    let execution = execution?.execution;
    let [continued] = updated.outputs.as_slice() else {
        anyhow::bail!("expected one continued Score output")
    };
    let update = json!({
        "consumes_original": updated.inputs == [reference.clone()],
        "output_input_index": continued.input,
        "storage_changed": continued.storage != original.storage,
        "same_methods": continued.methods == original.methods,
        "instance_traces": execution.traces.len(),
        "statement_inputs": execution.transaction.statement.inputs.len(),
        "statement_outputs": execution.transaction.statement.outputs.iter().map(|output| output.utxo).collect::<Vec<_>>(),
    });
    let end = contract.get_coordination_script("end")?;
    let (finished, execution) = call_coordination_script(
        &mut Store::new(&engine, Ctx::default()),
        &client,
        &wizer,
        &contract,
        &wasm,
        &end,
        &mut imports,
        vec![reference.into()],
        &mut [],
        &mut vec![],
        None,
    )
    .await?;
    execution?;
    let [event] = finished.events.as_slice() else {
        anyhow::bail!("expected one Score finish event")
    };
    ensure!(
        event.params.as_ref() == [0xa8, 0x01],
        "original Score finish encoding changed"
    );
    let Val::U64(argument) = unpack_val(Type::U64, &event.params)? else {
        anyhow::bail!("expected a u64 Score total")
    };
    Ok(json!({
        "creation": creation, "update": update,
        "event": {"abi": event.abi_name.as_ref(), "name": event.name.as_ref(), "argument": argument,
            "payload": hex::encode(&event.params)},
    }))
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> anyhow::Result<()> {
    let request: Value = serde_json::from_reader(io::stdin().lock())?;
    let source = request["source"]
        .as_str()
        .context("expected Score source")?;
    let restore = request["restore"]
        .as_bool()
        .context("expected restore selection")?;
    serde_json::to_writer(io::stdout().lock(), &observe(source, restore).await?)?;
    Ok(())
}
