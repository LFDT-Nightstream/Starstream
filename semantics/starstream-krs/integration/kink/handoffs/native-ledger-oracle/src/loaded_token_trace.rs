//! Observe a detached token restored in a separate component before script entry.

use anyhow::{Context, Result, ensure};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_interleaving_spec::interleaver::interleave_execution_only;
use starstream_interleaving_spec::{Out, QuintVerifier, ResourceHandle, Step, StorageKind, Trace};
use starstream_proving_runtime::{
    WasmTraceSink, build_component_templates, decode_captured_instance, enable_tracing,
    flat_value_root, register_tracing_component,
};
use starstream_runtime::{Contract, Host};
use starstream_types::encode_digest;
use wasmparser::ValType;
use wasmtime::component::{Component, Val};
use wasmtime::{Engine, Store};

use super::proving_harness::{Ctx, NoopContractLookup, compile_component};

fn verify_execution(traces: &[Trace]) -> Result<()> {
    let execution = interleave_execution_only(traces)?;
    QuintVerifier::new()?.verify(&execution)?;
    Ok(())
}

pub(super) fn verify_projection(inputs: &Value) -> Result<Value> {
    let traces: Vec<Trace> = serde_json::from_value(inputs["instances"].clone())?;
    verify_execution(&traces)?;
    Ok(json!({ "execution_replayed": true }))
}

pub(super) fn fixture_source(source: &Value) -> Result<String> {
    let encoded = source["$hex"].as_str().context("expected source bytes")?;
    Ok(String::from_utf8(hex::decode(encoded)?)?)
}

pub(super) fn registered_contract<H: Host + WasmTraceSink>(
    source: &str,
    store: &mut Store<H>,
) -> Result<Contract<H>> {
    let wasm = compile_component(source)?;
    let digest = Sha256::digest(&wasm).into();
    let contract = Contract::new(
        &Component::from_binary(store.engine(), &wasm)?,
        &encode_digest(&digest),
        NoopContractLookup,
    )?;
    let scripts = contract.coordination_script_names().collect::<Vec<_>>();
    let templates = build_component_templates(&wasm, &scripts, &digest)?;
    register_tracing_component(store.data_mut(), &wasm, &templates.bindings)?;
    Ok(contract)
}

pub(super) struct LoadedTokenCapture {
    pub traces: Vec<Trace>,
    cells: Value,
    entry_storage: Value,
}

pub(super) async fn capture(inputs: &Value) -> Result<LoadedTokenCapture> {
    let initial = inputs["initial_count"]
        .as_i64()
        .context("expected initial token count")?;
    let recipient = inputs["recipient"]
        .as_u64()
        .context("expected recipient key")?;
    let mut config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let mut store = Store::new(&engine, Ctx::default());
    let payment = registered_contract(&fixture_source(&inputs["payment_source"])?, &mut store)?;
    let token_contract =
        registered_contract(&fixture_source(&inputs["token_source"])?, &mut store)?;
    enable_tracing(&mut store)?;
    let coordinator = payment.instantiate(&mut store).await?;
    let token_instance = token_contract.instantiate(&mut store).await?;
    let token_export = token_contract.get_token("my-token")?;
    let token = token_instance
        .load_token(
            &mut store,
            &token_export,
            token_export.storage(),
            [("attached".to_owned(), Val::S64(initial))],
        )
        .await?;
    let loaded_id = store
        .data()
        .wasm_trace_registry()
        .instances()?
        .next()
        .context("missing token load")?
        .0;
    let resource = store.data_mut().table().push(token.clone())?;
    let handle = resource.try_into_resource_any(&mut store)?;
    coordinator
        .call_coordination_script(
            &mut store,
            &payment.get_coordination_script("send-single-token")?,
            [
                Val::Record(vec![("dummy".to_owned(), Val::U64(recipient))]),
                Val::Resource(handle),
            ],
            [],
        )
        .await?;

    let registry = store.data().wasm_trace_registry();
    let (_, root) = registry
        .instances()?
        .next()
        .context("missing coordinator")?;
    let root = decode_captured_instance(root, &mut std::iter::empty())?;
    let Some(Step::EnterCall { arguments, .. }) = root.0.first() else {
        anyhow::bail!("missing payment entry");
    };
    let [entry_recipient, 0, token_handle, 0] = arguments.0 else {
        anyhow::bail!("unexpected payment entry arguments {arguments:?}");
    };
    ensure!(
        entry_recipient == recipient,
        "the entry changed the recipient"
    );
    let token_handle = ResourceHandle(u32::try_from(token_handle)?);
    let constructed = root
        .0
        .iter()
        .find_map(|step| match step {
            Step::ReceiveNewResourceHandle { resource } => Some(resource.0),
            _ => None,
        })
        .context("missing received payment UTXO")?;
    let destination = root
        .0
        .iter()
        .find_map(|step| match step {
            Step::Upcast { source, result } if *source == constructed => Some(result.0),
            _ => None,
        })
        .context("missing payment UTXO upcast")?;
    ensure!(
        root.0.contains(&Step::Attach {
            token: token_handle,
            destination
        }),
        "the coordinator did not attach the loaded token to the constructed UTXO"
    );

    let mut entry_handles = [token_handle].into_iter();
    let mut traces = Vec::new();
    let mut token_process = None;
    let mut utxo_process = None;
    for (id, captured) in registry.instances()? {
        let trace = decode_captured_instance(captured, &mut entry_handles)?;
        match trace.0.first() {
            Some(Step::EnterCall { .. }) if traces.is_empty() => {}
            Some(Step::SetStorage {
                kind: StorageKind::Token { .. },
                ..
            }) if id == loaded_id => {
                ensure!(
                    token_process.replace(traces.len()).is_none(),
                    "repeated token load"
                );
            }
            Some(Step::EnterConstructor { .. }) => {
                ensure!(
                    utxo_process.replace(traces.len()).is_none(),
                    "repeated UTXO construction"
                );
            }
            step => anyhow::bail!("unexpected process entry {step:?}"),
        }
        traces.push(trace);
    }
    let token_process = token_process.context("token process was not captured")?;
    let utxo_process = utxo_process.context("UTXO process was not captured")?;
    let token_steps = &traces[token_process].0;
    let Some(Step::SetStorage {
        kind: StorageKind::Token { token_type_id },
        storage,
        entry_handle,
    }) = token_steps.first()
    else {
        anyhow::bail!("the token callback process did not start with a load");
    };
    let token_type_id = *token_type_id;
    let setter_words = storage.0;
    ensure!(
        *entry_handle == token_handle
            && *storage == flat_value_root(&[ValType::I64], &[initial as u64]),
        "the token load is inconsistent with the invocation"
    );
    let callbacks = token_steps
        .iter()
        .filter_map(|step| match step {
            Step::EnterAttach {
                token_type_id,
                destination,
            } => Some((*token_type_id, *destination)),
            _ => None,
        })
        .collect::<Vec<_>>();
    ensure!(
        matches!(callbacks.as_slice(), [(callback_type_id, _)] if *callback_type_id == token_type_id),
        "expected one attach entry in the loaded token process"
    );
    // These storage getters run after the execution-only replay boundary.
    let fields = token
        .storage(token_export.storage())
        .call_get(&mut store)
        .await?;
    let [(field, Val::S64(final_count))] = fields.as_slice() else {
        anyhow::bail!("expected one token storage field");
    };
    ensure!(
        field == "attached",
        "unexpected token storage field {field}"
    );
    let registry = store.data().wasm_trace_registry();
    let token_steps = decode_captured_instance(
        registry.instance(loaded_id)?,
        &mut [token_handle].into_iter(),
    )?;
    let Some(Step::GetTokenStorage {
        token_type_id: getter_type_id,
        storage: Out(getter_storage),
    }) = token_steps.0.last()
    else {
        anyhow::bail!("missing final token storage getter");
    };
    ensure!(
        *getter_type_id == token_type_id
            && *getter_storage == flat_value_root(&[ValType::I64], &[*final_count as u64]),
        "token storage observation did not match its getter"
    );
    let getter_words = getter_storage.0;
    let [output] = store.data().created.as_slice() else {
        anyhow::bail!("expected one PayToPublicKey output");
    };
    let output = output.clone();
    let pay_to = payment.get_utxo("pay-to-public-key")?;
    let fields = output
        .storage(pay_to.storage().context("missing payment storage")?)
        .call_get(&mut store)
        .await?;
    let output_recipient = fields
        .iter()
        .find_map(|(field, value)| match value {
            Val::S64(value) if field == "recipient" => Some(u64::try_from(*value)),
            _ => None,
        })
        .context("missing recipient in payment output")??;
    ensure!(
        output_recipient == recipient,
        "the output changed the recipient"
    );

    Ok(LoadedTokenCapture {
        traces,
        entry_storage: json!({
            "entry_binding": {
                "recipient": { "argument": 0, "value": entry_recipient },
                "token": { "argument": 1, "index": 0, "process": token_process },
            },
            "storage_boundary": {
                "field": field, "ty": "I64", "token": 0,
                "setter": setter_words, "terminal": getter_words,
            },
        }),
        cells: json!({
            "token_initial": initial,
            "token_final": final_count,
            "output_recipient": output_recipient,
            "attachment": { "Attached": { "token": 0, "token_process": token_process, "utxo": 0, "utxo_process": utxo_process } },
            "execution_replayed": true,
        }),
    })
}

pub(super) async fn observe(inputs: &Value) -> Result<Value> {
    let capture = capture(inputs).await?;
    verify_execution(&capture.traces)?;
    Ok(json!({
        "end": "final",
        "cells": capture.cells,
        "readings": [],
    }))
}

pub(super) async fn observe_entry_storage(inputs: &Value) -> Result<Value> {
    let capture = capture(inputs).await?;
    Ok(json!({ "end": "final", "cells": capture.entry_storage, "readings": [] }))
}
