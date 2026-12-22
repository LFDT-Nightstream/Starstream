//! Observe the original authorized-amount workflow with the prover disabled.

use std::collections::HashMap;
use std::io::{self, Read};

use anyhow::{Context, ensure};
use bytes::Bytes;
use serde_json::json;
use starstream_ledger::client::runtime::{
    Client, Ctx, call_coordination_script, compile_contract, prepare_verification,
};
use starstream_ledger::wrpc::unpack_val;
use starstream_ledger::{TransactionInput, TransactionOutput};
use starstream_proving_runtime::WasmSize;
use wasmtime::component::{Type, Val};
use wasmtime::{Engine, Store};
use wasmtime_wizer::Wizer;

#[allow(dead_code)]
#[path = "/PINNED/starstream-runtime/tests/common/mod.rs"]
mod runtime_common;

struct Input(Option<TransactionOutput>);

impl Client for Input {
    async fn get_contract(&self, _: [u8; 32]) -> anyhow::Result<Bytes> {
        anyhow::bail!("the authorized-amount fixture imports no contract")
    }

    async fn get_input_utxo(&self, input: &TransactionInput) -> anyhow::Result<TransactionOutput> {
        ensure!(input.index == 0, "unexpected input index");
        self.0.clone().context("unexpected input lookup")
    }
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> anyhow::Result<()> {
    let mut source = String::new();
    io::stdin().read_to_string(&mut source)?;
    let wasm = runtime_common::compile_contract(&source)?;
    let mut config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let wizer = Wizer::new();
    let mut imports = HashMap::new();
    let contract =
        compile_contract(&Input(None), &engine, &wizer, &wasm, None, &mut imports).await?;
    let create = contract.get_coordination_script("create")?;
    let (created, call) = call_coordination_script(
        &mut Store::new(&engine, Ctx::default()),
        &Input(None),
        &wizer,
        &contract,
        &wasm,
        &create,
        &mut imports,
        vec![],
        &mut [],
        &mut vec![],
        None,
    )
    .await?;
    let call = call?;
    ensure!(
        call.programs.len() == 1,
        "creation has one retained program"
    );
    ensure!(
        created.proof.is_empty() && call.proof_timings.is_none(),
        "proving must be disabled"
    );
    let [stored] = created.outputs.as_slice() else {
        anyhow::bail!("expected one created output")
    };
    let resource = contract.get_utxo("stored-amount")?;
    let storage = resource
        .storage()
        .context("expected StoredAmount storage interface")?;
    let Val::Record(fields) = unpack_val(Type::Record(storage.ty().clone()), &stored.storage)?
    else {
        anyhow::bail!("expected StoredAmount storage record")
    };
    let amount = |field: &str| {
        fields
            .iter()
            .find_map(|(name, value)| match value {
                Val::S64(value) if name == field => Some(*value as u64),
                Val::U64(value) if name == field => Some(*value),
                _ => None,
            })
            .with_context(|| format!("missing StoredAmount.{field}"))
    };
    let client = Input(Some(stored.clone()));
    let reference = TransactionInput::new(created.digest()?, 0);
    let denied = contract.get_coordination_script("denied")?;
    let denial = call_coordination_script(
        &mut Store::new(&engine, Ctx::default()),
        &client,
        &wizer,
        &contract,
        &wasm,
        &denied,
        &mut imports,
        vec![reference.clone().into()],
        &mut [],
        &mut vec![],
        None,
    )
    .await
    .err()
    .context("expected authorization to abort denied transaction")?;
    const UNHANDLED: &str = "effect not handled: ";
    let diagnostic = format!("{denial:#}");
    let (effect, arguments) = diagnostic
        .split_once(UNHANDLED)
        .and_then(|(_, effect)| effect.split_once("[U64("))
        .context("expected an unhandled effect with a u64 argument")?;
    ensure!(
        effect == "amount::authorize",
        "unexpected unhandled effect {effect}"
    );
    let owner: u64 = arguments
        .strip_suffix(")]")
        .context("expected one effect argument")?
        .parse()?;

    let spend = contract.get_coordination_script("spend")?;
    let (spent, call) = call_coordination_script(
        &mut Store::new(&engine, Ctx::default()),
        &client,
        &wizer,
        &contract,
        &wasm,
        &spend,
        &mut imports,
        vec![reference.clone().into()],
        &mut [],
        &mut vec![],
        None,
    )
    .await?;
    let call = call?;
    ensure!(
        call.programs.len() == 2,
        "retains the coordinator and the input snapshot"
    );
    prepare_verification(&call.programs, [WasmSize::Small])?;
    ensure!(
        call.execution.transaction.statement.outputs.is_empty(),
        "expected no statement outputs"
    );
    let [event] = spent.events.as_slice() else {
        anyhow::bail!("expected one observed amount")
    };
    ensure!(
        event.params.as_ref() == [100],
        "original amount event encoding changed"
    );
    let Val::U64(argument) = unpack_val(Type::U64, &event.params)? else {
        anyhow::bail!("expected a u64 amount")
    };
    serde_json::to_writer(
        io::stdout().lock(),
        &json!({
            "creation": {"inputs": created.inputs.len(), "outputs": created.outputs.len(),
                "balance": amount("balance")?, "owner": amount("owner")?},
            "denied": {"effect": effect, "owner": owner},
            "spend": {"consumes_original": spent.inputs == [reference], "outputs": spent.outputs.len(),
                "statement_outputs": call.execution.transaction.statement.outputs.len(),
                "abi": event.abi_name.as_ref(), "name": event.name.as_ref(), "argument": argument,
                "payload": hex::encode(&event.params)},
        }),
    )?;
    Ok(())
}
