//! Observe the exact linked create and spend with the ledger client and no prover.

use std::collections::HashMap;
use std::io::{self, Read};

use anyhow::{Context, ensure};
use bytes::Bytes;
use serde_json::{Value, json};
use starstream_interleaving_spec::{MethodHash, Step};
use starstream_ledger::client::runtime::{
    Client, Ctx, TracedCall, call_coordination_script, compile_contract,
};
use starstream_ledger::{Transaction, TransactionInput, TransactionOutput};
use starstream_proving_runtime::flat_value_root;
use wasmparser::ValType;
use wasmtime::{Engine, Store};
use wasmtime_wizer::Wizer;

#[allow(dead_code)]
#[path = "/PINNED/starstream-runtime/tests/common/mod.rs"]
mod runtime_common;

#[derive(Default)]
struct Input(Option<(TransactionInput, TransactionOutput)>);

impl Client for Input {
    async fn get_contract(&self, _: [u8; 32]) -> anyhow::Result<Bytes> {
        anyhow::bail!("the coordination fixture imports no contract")
    }

    async fn get_input_utxo(&self, input: &TransactionInput) -> anyhow::Result<TransactionOutput> {
        let (reference, output) = self.0.as_ref().context("unexpected input lookup")?;
        ensure!(input == reference, "unexpected input reference");
        Ok(output.clone())
    }
}

fn observe(transaction: &Transaction, call: &TracedCall, argument: u64) -> anyhow::Result<Value> {
    ensure!(transaction.proof.is_empty() && call.proof_timings.is_none());
    let [output] = transaction.outputs.as_slice() else {
        anyhow::bail!("expected one surviving output")
    };
    let execution = &call.execution;
    let statement = &execution.transaction.statement;
    let [published] = statement.outputs.as_slice() else {
        anyhow::bail!("expected one statement output")
    };
    let methods: Vec<_> = output
        .methods
        .iter()
        .map(|&(a, b, c, d)| MethodHash::from_u64_words([a, b, c, d]))
        .collect();
    let [method] = methods.as_slice() else {
        anyhow::bail!("expected one method")
    };
    ensure!(
        published.methods == methods,
        "output ABI differs from statement"
    );
    let calls: Vec<_> = execution
        .transaction
        .execution
        .0
        .iter()
        .filter_map(|step| match step {
            Step::CallMethod {
                method, arguments, ..
            } => Some((*method, arguments)),
            _ => None,
        })
        .collect();
    ensure!(calls == [(*method, &flat_value_root(&[ValType::I64], &[argument]))]);
    Ok(json!({
        "inputs": transaction.inputs.len(),
        "output_previous_input": output.input,
        "method": method.to_hex(),
        "method_argument": argument,
        "events": transaction.events.len(),
        "processes": execution.traces.len(),
        "statement_inputs": statement.inputs.len(),
        "statement_output": published.utxo,
    }))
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
    let contract = compile_contract(
        &Input::default(),
        &engine,
        &wizer,
        &wasm,
        None,
        &mut imports,
    )
    .await?;

    let example = contract.get_coordination_script("example")?;
    let (created, create_trace) = call_coordination_script(
        &mut Store::new(&engine, Ctx::default()),
        &Input::default(),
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
    let create_trace = create_trace?;
    let creation = observe(&created, &create_trace, 13)?;
    let original = &created.outputs[0];
    let digest = created.digest()?;
    let reference = TransactionInput::new(digest, 0);

    let again = contract.get_coordination_script("again")?;
    let (continued, continuation_trace) = call_coordination_script(
        &mut Store::new(&engine, Ctx::default()),
        &Input(Some((reference.clone(), original.clone()))),
        &wizer,
        &contract,
        &wasm,
        &again,
        &mut imports,
        vec![reference.clone().into()],
        &mut [],
        &mut vec![],
        None,
    )
    .await?;
    let continuation_trace = continuation_trace?;
    let continuation = observe(&continued, &continuation_trace, 21)?;
    let output = &continued.outputs[0];
    let [input] = continuation_trace
        .execution
        .transaction
        .statement
        .inputs
        .as_slice()
    else {
        anyhow::bail!("expected one statement input")
    };
    let published = &create_trace.execution.transaction.statement.outputs[0];
    ensure!(
        input.methods == published.methods,
        "input method set differs from creation"
    );
    ensure!(
        input.storage == published.storage,
        "input root differs from the original output root"
    );

    if std::env::args().any(|arg| arg == "--detail") {
        eprintln!(
            "{}",
            json!({
                "created_digest": hex::encode(digest),
                "contract": hex::encode(original.contract),
                "export": original.instance,
                "creation_statement": create_trace.execution.transaction.statement,
                "continuation_statement": continuation_trace.execution.transaction.statement,
                "original_storage": hex::encode(&original.storage),
                "continued_storage": hex::encode(&output.storage),
            })
        );
    }
    serde_json::to_writer(
        io::stdout().lock(),
        &json!({
            "creation": creation,
            "continuation": continuation,
            "link": {
                "reference_index": reference.index,
                "consumes_original": continued.inputs == [reference],
                "same_export": output.contract == original.contract && output.instance == original.instance,
                "same_methods": output.methods == original.methods,
            }
        }),
    )?;
    Ok(())
}
