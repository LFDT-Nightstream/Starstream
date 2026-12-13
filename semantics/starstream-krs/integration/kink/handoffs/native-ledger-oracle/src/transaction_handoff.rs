//! Provisional reference for the shared guest and trace handoffs.
//!
//! It builds a transaction with the native client. Submission and proof
//! verification are separate operations.

use std::collections::{BTreeMap, HashMap};
use std::path::Path;

use anyhow::{Context, Result, anyhow, ensure};
use bytes::Bytes;
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_compiler::{TypecheckOptions, typecheck_modules};
use starstream_ledger::client::CoordinationScriptArg;
use starstream_ledger::client::runtime::{
    Client, CompiledContract, Contract, Ctx, TracedCall, call_coordination_script,
    compile_contract, lock,
};
use starstream_ledger::wrpc::unpack_val;
use starstream_ledger::{Transaction, TransactionInput, TransactionOutput};
use wasmtime::component::{Type, Val};
use wasmtime::{Engine, Store, Trap};
use wasmtime_wizer::Wizer;

use super::fixture::load_fixture;

#[derive(Default)]
struct FixtureClient {
    artifacts: HashMap<[u8; 32], Bytes>,
    inputs: BTreeMap<TransactionInput, TransactionOutput>,
}

impl Client for FixtureClient {
    async fn get_contract(&self, digest: [u8; 32]) -> Result<Bytes> {
        self.artifacts
            .get(&digest)
            .cloned()
            .context("missing fixture contract")
    }

    async fn get_input_utxo(&self, input: &TransactionInput) -> Result<TransactionOutput> {
        self.inputs
            .get(input)
            .cloned()
            .context("missing fixture output")
    }
}

struct NativeHost {
    engine: Engine,
    wizer: Wizer,
    root_bytes: Bytes,
    root: CompiledContract,
    imports: HashMap<[u8; 32], Contract>,
}

impl NativeHost {
    async fn invoke(
        &mut self,
        client: &FixtureClient,
        name: &str,
        arguments: Vec<CoordinationScriptArg>,
    ) -> wasmtime::Result<(Transaction, wasmtime::Result<TracedCall>)> {
        let mut store = Store::new(&self.engine, Ctx::default());
        self.invoke_in_store(&mut store, client, name, arguments)
            .await
    }

    async fn invoke_in_store(
        &mut self,
        store: &mut Store<Ctx>,
        client: &FixtureClient,
        name: &str,
        arguments: Vec<CoordinationScriptArg>,
    ) -> wasmtime::Result<(Transaction, wasmtime::Result<TracedCall>)> {
        let export = self.root.get_coordination_script(name)?;
        call_coordination_script(
            store,
            client,
            &self.wizer,
            &self.root,
            &self.root_bytes,
            &export,
            &mut self.imports,
            arguments,
            BTreeMap::new(),
            &mut [],
            &mut Vec::new(),
            None,
        )
        .await
    }
}

fn counter_storage(ty: &Type, output: &TransactionOutput) -> Result<i64> {
    let Val::Record(fields) = unpack_val(ty.clone(), &output.storage)? else {
        return Err(anyhow!("expected Counter storage to be a record"));
    };
    counter_count(fields)
}

fn counter_count(fields: Vec<(String, Val)>) -> Result<i64> {
    fields
        .into_iter()
        .find_map(|(name, value)| match value {
            Val::S64(count) if name == "count" => Some(count),
            _ => None,
        })
        .context("expected Counter.count as an i64")
}

async fn failed_storage_read(store: &mut Store<Ctx>) -> Result<String> {
    let utxo = store
        .data()
        .outputs
        .first()
        .context("expected a loaded input")?
        .clone();
    let storage = {
        let cx = lock(utxo.context())?;
        cx.export
            .storage()
            .context("Counter has no storage export")?
            .clone()
    };
    match utxo.storage(&storage).call_get(store).await {
        Ok(fields) => Ok(format!(
            "Counter.count was readable after trap: {}",
            counter_count(fields)?
        )),
        Err(error) => Ok(error
            .downcast_ref::<Trap>()
            .context("expected a storage getter trap")?
            .to_string()),
    }
}

pub(super) async fn observe(inputs: &Value) -> Result<Value> {
    let arguments = inputs["fixture_arguments"]
        .as_array()
        .context("missing fixture arguments")?;
    let [seed, first, second] = arguments.as_slice() else {
        return Err(anyhow!("expected a seed and two initial storage values"));
    };
    let seed = seed.as_i64().context("seed is not an i64")?;
    let initial = [
        first
            .as_i64()
            .context("first initial value is not an i64")?,
        second
            .as_i64()
            .context("second initial value is not an i64")?,
    ];
    let bad_export = inputs["fixture_bad_export"].as_bool().unwrap_or(false);
    let repository = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../../../..");
    let (entry_path, graph) =
        load_fixture(inputs, &repository).map_err(|error| anyhow!("{error}"))?;
    let graph = graph.map_err(|errors| anyhow!("load workspace: {errors:?}"))?;
    let entry = graph
        .find_by_path(&entry_path)
        .context("missing root module")?;
    let typed = typecheck_modules(&graph, TypecheckOptions::default())
        .map_err(|failure| anyhow!("check workspace: {:?}", failure.errors))?;
    ensure!(
        typed.contract_entries().any(|id| id == entry),
        "root must be a contract entry"
    );

    let mut client = FixtureClient::default();
    let mut root_bytes = None;
    for id in typed.contract_entries() {
        let compiled = starstream_to_wasm::compile_contract(&typed, id);
        ensure!(
            compiled.errors.is_empty(),
            "emit fixture: {:?}",
            compiled.errors
        );
        let component = compiled.to_component().map_err(|err| anyhow!("{err:#}"))?;
        let bytes = Bytes::copy_from_slice(&component);
        if id == entry {
            root_bytes = Some(bytes);
        } else {
            client
                .artifacts
                .insert(Sha256::digest(&bytes).into(), bytes);
        }
    }
    let root_bytes = root_bytes.context("missing emitted root component")?;
    let mut config = wasmtime::Config::default();
    starstream_ledger::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let wizer = Wizer::new();
    let mut imports = HashMap::new();
    let digest = Sha256::digest(&root_bytes).into();
    let root =
        compile_contract(&client, &engine, &wizer, &root_bytes, &digest, &mut imports).await?;
    let counter = root.get_utxo("counter")?;
    let storage = counter.storage().context("Counter has no storage export")?;
    let storage_ty = Type::Record(storage.ty().clone());
    let mut host = NativeHost {
        engine,
        wizer,
        root_bytes,
        root,
        imports,
    };
    let references = [TransactionInput::genesis(0), TransactionInput::genesis(1)];
    for (reference, count) in references.iter().zip(initial) {
        let (created, _) = host
            .invoke(&client, "setup", vec![Val::S64(count).into()])
            .await?;
        let [mut output] = created.outputs.try_into().map_err(|outputs: Vec<_>| {
            anyhow!("setup should create one UTXO, produced {}", outputs.len())
        })?;
        if bad_export && reference == &references[0] {
            output.instance = "missing-counter".into();
        }
        client.inputs.insert(reference.clone(), output);
    }

    ensure!(
        client
            .inputs
            .values()
            .all(|output| output.contract == digest),
        "setup snapshot belongs to a different component"
    );
    let mut arguments = vec![Val::S64(seed).into()];
    arguments.extend(references.iter().cloned().map(CoordinationScriptArg::Utxo));
    let loaded_inputs = references
        .iter()
        .map(|reference| {
            let output = &client.inputs[reference];
            Ok(json!({
                "reference": reference,
                "snapshot": output,
                "contract": output.contract,
                "count": counter_storage(&storage_ty, output)?,
            }))
        })
        .collect::<Result<Vec<_>>>()?;
    let mut attempt = Store::new(&host.engine, Ctx::default());
    let result = host
        .invoke_in_store(&mut attempt, &client, "run", arguments)
        .await;
    let (guest, trace) = match result {
        Ok((transaction, capture)) => {
            let outputs = transaction.outputs.iter().map(|output| {
                Ok(json!({
                    "contract": output.contract,
                    "instance": output.instance,
                    "methods": output.methods.iter().map(|(a, b, c, d)| [*a, *b, *c, *d]).collect::<Vec<_>>(),
                    "input": output.input,
                    "count": counter_storage(&storage_ty, output)?,
                    "encoded_storage": hex::encode(&output.storage),
                }))
            }).collect::<Result<Vec<_>>>()?;
            let trace = match capture {
                Ok(call) => {
                    let execution = call.execution;
                    let transaction = execution.transaction;
                    json!({
                        "outcome": "captured",
                        "instances": execution.traces,
                        "coordinator_processes": transaction.coordinators.iter().map(|index| index.0).collect::<Vec<_>>(),
                        "utxo_processes": transaction.utxos.iter().map(|index| index.0).collect::<Vec<_>>(),
                        "token_processes": transaction.tokens.iter().map(|index| index.0).collect::<Vec<_>>(),
                        "steps": transaction.trace,
                        "statement": transaction.statement,
                    })
                }
                Err(error) => json!({"outcome": "unavailable", "reason": format!("{error:#}")}),
            };
            (
                json!({
                    "outcome": "returned",
                    "inputs": transaction.inputs,
                    "outputs": outputs,
                    "application_events": transaction.events,
                }),
                trace,
            )
        }
        Err(error) if bad_export && format!("{error:#}").contains("export not found") => (
            json!({"outcome": "rejected-input", "reason": "input-resource-export"}),
            json!({"outcome": "unavailable", "reason": "input was rejected before root invocation"}),
        ),
        Err(error) => {
            let Some(trap) = error.downcast_ref::<Trap>() else {
                return Err(error.into());
            };
            let buffered_events = attempt.data().events.clone();
            let unavailable = failed_storage_read(&mut attempt).await?;
            let mut reloaded_inputs = Vec::new();
            for reference in &references {
                let output = client.get_input_utxo(reference).await?;
                reloaded_inputs.push((reference.index, counter_storage(&storage_ty, &output)?));
            }
            (
                json!({"outcome": "trapped", "reason": trap.to_string(),
                "buffered_events": buffered_events, "reloaded_inputs": reloaded_inputs }),
                json!({"outcome": "unavailable", "reason": format!("native client returned before trace collection. Failed-store getter: {unavailable}")}),
            )
        }
    };
    Ok(json!({
        "end": "final",
        "cells": {
            "loaded_inputs": loaded_inputs,
            "guest": guest,
            "trace": trace,
        },
        "readings": [],
    }))
}
