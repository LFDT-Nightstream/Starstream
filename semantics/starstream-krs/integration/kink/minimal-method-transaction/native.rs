use std::io;

use anyhow::{Context, Result, ensure};
use serde_json::{Value, json};
use starstream_interleaving_prover::CoroutineId;
use starstream_interleaving_spec::interleaver::{
    interleave_execution_only, interleave_transaction,
};
use starstream_interleaving_spec::{
    EntryCall, MethodHash, QuintError, QuintVerifier, StarstreamValue, Step, Trace,
};
use starstream_proving_runtime::{CapturedExecution, decode_captured_execution};

#[path = "archive/starstream-proving-runtime/tests/common/mod.rs"]
#[allow(unused_imports, unexpected_cfgs)]
mod common;

fn method_hash(name: &str) -> MethodHash {
    starstream_proving_runtime::method_hash_from_name(name)
}

include!("wrong-type-method.rs");

fn rejected_call(execution: &Trace, verifier: &QuintVerifier) -> Result<Value> {
    let (invalid, changed_index) = call_other_types_method(execution);
    let Step::CallMethod {
        method: original, ..
    } = &execution.0[changed_index]
    else {
        anyhow::bail!("expected the original reset call")
    };
    let Step::CallMethod {
        method: foreign, ..
    } = &invalid.0[changed_index]
    else {
        anyhow::bail!("expected the changed call")
    };
    let error = verifier
        .verify(&invalid)
        .expect_err("wrong-type method must be rejected");
    let QuintError::RejectedStep { index, step, .. } = error else {
        anyhow::bail!("expected a disabled Quint step, got {error:?}")
    };
    ensure!(
        index == changed_index && *step == invalid.0[index],
        "Quint refused a different step"
    );
    Ok(json!({
        "index": index,
        "call": step,
        "enter": invalid.0[index + 1],
        "original_selector": original.to_hex(),
        "foreign_selector": foreign.to_hex(),
    }))
}

fn trace_bindings(
    captured: &common::TracedExecution,
    decoded: &CapturedExecution,
) -> Result<Vec<Value>> {
    ensure!(
        decoded.traces == captured.semantic_traces(),
        "registry decoded a different instance history"
    );
    let transaction = &decoded.transaction;
    ensure!(
        transaction.trace == captured.transaction.trace
            && transaction.statement == captured.transaction.statement,
        "registry decoded a different transaction"
    );
    ensure!(
        transaction.tokens.is_empty(),
        "the two-UTXO fixture has no token histories"
    );
    let mut owners: Vec<_> = transaction
        .coordinators
        .iter()
        .enumerate()
        .map(|(slot, process)| (CoroutineId::Coord(1 + slot as u32), process))
        .chain(
            transaction
                .utxos
                .iter()
                .enumerate()
                .map(|(slot, process)| (CoroutineId::Utxo(slot as u32), process)),
        )
        .collect();
    owners.sort_by_key(|(_, process)| process.0);
    ensure!(owners.len() == decoded.traces.len() && captured.commitments.len() == owners.len());
    owners
        .into_iter()
        .enumerate()
        .map(|(index, (id, process))| {
            ensure!(
                index == process.0,
                "a captured instance is missing or repeated"
            );
            let chain = captured
                .commitments
                .get(&id.encoded())
                .context("missing native coroutine chain")?;
            let owner = match id {
                CoroutineId::Coord(index) => json!({ "Coord": index }),
                CoroutineId::Utxo(index) => json!({ "Utxo": index }),
                CoroutineId::Token(_) => anyhow::bail!("unexpected token owner"),
            };
            Ok(json!({ "owner": owner, "process": index, "packed": id.encoded(), "chain": chain }))
        })
        .collect()
}

async fn execution_observation(
    request: &Value,
    peer: &str,
    verifier: &QuintVerifier,
    wrong_type_method: bool,
) -> Result<Value> {
    let (execution, process_count) = match peer {
        "native-capture" => {
            let source = request["source"].as_str().context("missing exact source")?;
            let capture = common::trace_coordination_script(source, "example").await?;
            let mut traces = capture.semantic_traces();
            for (slot, index) in capture.transaction.utxos.iter().enumerate() {
                let steps = &mut traces[index.0].0;
                let output = capture
                    .transaction
                    .statement
                    .outputs
                    .iter()
                    .find(|output| output.utxo as usize == slot);
                if let Some(output) = output {
                    let Some(Step::GetStorage { storage }) = steps.pop() else {
                        anyhow::bail!("missing transaction collector getter at allocation {slot}")
                    };
                    ensure!(
                        storage.0 == output.storage,
                        "getter differs from output at allocation {slot}"
                    );
                } else {
                    ensure!(
                        !matches!(steps.last(), Some(Step::GetStorage { .. })),
                        "unexpected getter at consumed allocation {slot}"
                    );
                }
            }
            let execution = interleave_execution_only(&traces)?;
            ensure!(
                execution == capture.transaction.execution,
                "execution-only scheduling changed the captured history"
            );
            (execution, traces.len())
        }
        "guest-projection" => {
            let traces: Vec<Trace> = serde_json::from_value(request["instances"].clone())?;
            (interleave_execution_only(&traces)?, traces.len())
        }
        _ => anyhow::bail!("expected native-capture or guest-projection"),
    };
    verifier.verify(&execution)?;
    let rejection = wrong_type_method
        .then(|| rejected_call(&execution, verifier))
        .transpose()?;
    Ok(
        json!({ "trace": execution, "process_count": process_count, "wrong_type_rejection": rejection }),
    )
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<()> {
    let request: Value = serde_json::from_reader(io::stdin().lock())?;
    let peer = std::env::args().nth(1).context("missing replay peer")?;
    let quint = request["quint"].as_str().context("missing Quint command")?;
    let verifier = QuintVerifier::with_command(quint)?;
    let wrong_type_method = std::env::args().any(|arg| arg == "--wrong-type-method");
    let storage_counter = std::env::args().any(|arg| arg == "--storage-counter-statement");
    let coroutine_bindings = std::env::args().any(|arg| arg == "--coroutine-bindings");
    ensure!(
        !coroutine_bindings || peer == "native-capture",
        "coroutine commitments require native capture"
    );
    if std::env::args().any(|arg| arg == "--execution-only") {
        ensure!(
            !storage_counter && !coroutine_bindings,
            "statement and commitments need a full transaction"
        );
        serde_json::to_writer(
            io::stdout().lock(),
            &execution_observation(&request, &peer, &verifier, wrong_type_method).await?,
        )?;
        return Ok(());
    }
    ensure!(
        !wrong_type_method,
        "wrong-type method replay uses execution-only mode"
    );
    let (transaction, process_count, output_storage, bindings) = match peer.as_str() {
        "native-capture" => {
            let source = request["source"].as_str().context("missing exact source")?;
            if storage_counter {
                ensure!(
                    source == common::STORAGE_COUNTER,
                    "expected the pinned storage counter"
                );
            }
            let script = request["script"].as_str().unwrap_or("example");
            let (captured, bindings) = if coroutine_bindings {
                let (traced, registry) =
                    common::trace_coordination_script_with_registry(source, script).await?;
                let decoded = decode_captured_execution(&registry, [])?;
                let bindings = trace_bindings(&traced, &decoded)?;
                (traced, Some(bindings))
            } else {
                (
                    common::trace_coordination_script(source, script).await?,
                    None,
                )
            };
            if storage_counter {
                ensure!(
                    captured.instances.len() == 2,
                    "expected coordinator and UTXO histories"
                );
                let Some(Step::EnterCall { method, arguments }) =
                    captured.instances[0].steps.0.first()
                else {
                    anyhow::bail!("expected the coordinator entry call");
                };
                ensure!(
                    *arguments == StarstreamValue::UNIT_VALUE,
                    "expected unit entry arguments"
                );
                let entry = EntryCall {
                    script: *method,
                    arguments: arguments.clone(),
                };
                ensure!(
                    captured.transaction.statement == common::storage_counter_statement(entry),
                    "capture differs from the pinned storage-counter statement"
                );
            }
            ensure!(
                captured.storage.len() == captured.transaction.statement.outputs.len(),
                "getter/output count mismatch"
            );
            let output_storage = captured
                .storage
                .iter()
                .map(|record| {
                    let fields = record.iter().map(|(name, _)| name).collect::<Vec<_>>();
                    let scalars = record
                        .iter()
                        .filter_map(|(name, value)| {
                            if let wasmtime::component::Val::S64(value) = value {
                                Some((name, *value as u64))
                            } else {
                                None
                            }
                        })
                        .collect::<std::collections::BTreeMap<_, _>>();
                    json!({ "fields": fields, "scalars": scalars })
                })
                .collect::<Vec<_>>();
            (
                captured.transaction,
                captured.instances.len(),
                output_storage,
                bindings,
            )
        }
        "guest-projection" => {
            let traces: Vec<Trace> = serde_json::from_value(request["instances"].clone())?;
            (
                interleave_transaction(&traces)?,
                traces.len(),
                Vec::new(),
                None,
            )
        }
        _ => anyhow::bail!("expected native-capture or guest-projection"),
    };
    verifier.verify_transaction(&transaction.trace, &transaction.statement)?;
    serde_json::to_writer(
        io::stdout().lock(),
        &json!({
            "trace": transaction.trace,
            "statement": transaction.statement,
            "process_count": process_count,
            "storage_fields": output_storage.first().map(|record| &record["fields"]),
            "scalar_storage": output_storage.first().map(|record| &record["scalars"]),
            "output_storage": output_storage,
            "coroutine_bindings": bindings,
        }),
    )?;
    Ok(())
}
