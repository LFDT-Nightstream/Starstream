use anyhow::{Context, Result, bail, ensure};
use serde_json::{Value, json};
use starstream_interleaving_prover::CoroutineId;
use starstream_interleaving_spec::interleaver::interleave_execution_only;
use starstream_interleaving_spec::lean::{VerificationError, verify, verify_transaction};
use starstream_interleaving_spec::{
    ResourceHandle, Step, StorageKind, Trace, TransactionStatement,
};

use super::{loaded_token_trace, mixed_token_trace};

fn entry_resource(trace: &Trace, handle: ResourceHandle) -> Result<CoroutineId> {
    let Some(
        [
            Step::BeginExecution { resource_ids, .. },
            Step::EnterCall { resources, .. },
        ],
    ) = trace
        .0
        .windows(2)
        .find(|steps| matches!(steps[0], Step::BeginExecution { .. }))
    else {
        bail!("missing entry call");
    };
    resource_ids
        .iter()
        .enumerate()
        .find_map(|(lane, id)| {
            if resources.kind(lane) != 0 && resources.handles[lane] == handle.0 {
                CoroutineId::from_packed(*id)
            } else {
                None
            }
        })
        .context("unbound entry handle")
}

pub(super) async fn observe_native(inputs: &Value) -> Result<Value> {
    if inputs.get("extension").is_some() {
        let capture = mixed_token_trace::capture_loaded(inputs, "confirm-payment", None).await?;
        observe_entry(&capture.transaction.trace, &capture.transaction.statement)
    } else {
        let capture = loaded_token_trace::capture(inputs).await?;
        observe_attachment(&capture.traces)
    }
}

pub(super) fn observe_projection(inputs: &Value) -> Result<Value> {
    if let Some(instances) = inputs.get("instances") {
        let traces: Vec<Trace> = serde_json::from_value(instances.clone())?;
        observe_attachment(&traces)
    } else {
        let trace = serde_json::from_value(inputs["steps"].clone())?;
        let statement = serde_json::from_value(inputs["statement"].clone())?;
        observe_entry(&trace, &statement)
    }
}

fn expect_rejection(
    result: std::result::Result<(), VerificationError>,
    step: usize,
    change: &str,
) -> Result<()> {
    match result {
        Err(VerificationError::RejectedStep { index }) if index == step => Ok(()),
        Err(error) => {
            Err(error).with_context(|| format!("{change}: expected rejection at step {step}"))
        }
        Ok(()) => bail!("{change}: Lean accepted the changed trace"),
    }
}

fn observe_entry(trace: &Trace, statement: &TransactionStatement) -> Result<Value> {
    verify_transaction(trace, statement)?;
    let utxo_alias = trace
        .0
        .iter()
        .find_map(|step| match step {
            Step::SetStorage {
                kind: StorageKind::Utxo,
                entry_handle,
                ..
            } => Some(*entry_handle),
            _ => None,
        })
        .context("missing UTXO storage setter")?;
    let token_alias = trace
        .0
        .iter()
        .find_map(|step| match step {
            Step::SetStorage {
                kind: StorageKind::Token { .. },
                entry_handle,
                ..
            } => Some(*entry_handle),
            _ => None,
        })
        .context("missing token storage setter")?;

    let (CoroutineId::Utxo(utxo_id), CoroutineId::Token(token_id)) = (
        entry_resource(trace, utxo_alias)?,
        entry_resource(trace, token_alias)?,
    ) else {
        bail!("input setters did not bind the UTXO and token to the entry coordinator");
    };
    let input = statement
        .input_tokens
        .get(token_id as usize)
        .context("missing token input")?;
    ensure!(
        input.owner == utxo_id,
        "the restored token did not retain its input owner"
    );

    let entry = trace
        .0
        .iter()
        .position(|step| matches!(step, Step::EnterCall { .. }))
        .context("missing entry call")?;
    let mut changed = trace.clone();
    changed.0.insert(
        entry + 1,
        Step::Attach {
            token: token_alias,
            destination: utxo_alias,
        },
    );
    expect_rejection(
        verify_transaction(&changed, statement),
        entry + 1,
        "attach an owned input token",
    )?;

    Ok(json!({
        "end": "final",
        "cells": {
            "bindings": { "Input": {
                "utxo": utxo_id,
                "token": token_id,
                "owner": input.owner,
                "owned_attach_rejected": true,
            } },
            "aliases": [utxo_alias.0, token_alias.0],
        },
        "readings": [],
    }))
}

fn observe_attachment(traces: &[Trace]) -> Result<Value> {
    let trace = &interleave_execution_only(traces)?;
    verify(trace)?;
    let (attach, token_alias, caller_alias) = trace
        .0
        .iter()
        .enumerate()
        .find_map(|(index, step)| match step {
            Step::Attach { token, destination } => Some((index, *token, *destination)),
            _ => None,
        })
        .context("missing attachment call")?;
    let Some(
        [
            Step::EnterAttach {
                destination: callback_alias,
                ..
            },
            Step::Return { .. },
            Step::ReceiveCallResult { .. },
        ],
    ) = trace.0.get(attach + 1..attach + 4)
    else {
        bail!("expected an attachment entry, return, and receipt");
    };
    let (entered, received) = (attach + 1, attach + 3);
    let CoroutineId::Token(token_id) = entry_resource(trace, token_alias)? else {
        bail!("attachment did not resolve its token handle");
    };
    let mut payments = traces
        .iter()
        .filter(|local| matches!(local.0.first(), Some(Step::EnterConstructor { .. })))
        .enumerate()
        .filter_map(|(id, local)| {
            local.0.iter().find_map(|step| match step {
                Step::RegisterMethod { method } => Some((id, *method)),
                _ => None,
            })
        });
    let (utxo_id, method) = payments.next().context("missing payment UTXO method")?;
    ensure!(
        payments.next().is_none(),
        "expected one payment UTXO with a method"
    );
    let mut probe = trace.clone();
    for (index, resource) in [(entered + 1, *callback_alias), (attach, caller_alias)] {
        probe.0.insert(
            index,
            Step::HasMethod {
                resource,
                method,
                present: true.into(),
            },
        );
    }
    verify(&probe).context("attachment handles did not both resolve to the payment UTXO")?;

    let mut wrong_interface = trace.clone();
    let Step::EnterAttach { token_type_id, .. } = &mut wrong_interface.0[entered] else {
        unreachable!("callback entry was selected above");
    };
    *token_type_id ^= 1;
    expect_rejection(
        verify(&wrong_interface),
        entered,
        "wrong attachment interface",
    )?;
    let mut repeated = trace.clone();
    repeated.0.insert(received + 1, trace.0[attach].clone());
    expect_rejection(
        verify(&repeated),
        received + 1,
        "repeat the completed attachment",
    )?;

    Ok(json!({
        "end": "final",
        "cells": {
            "bindings": { "Attachment": {
                "token": token_id,
                "owner": utxo_id,
                "callback_destination": utxo_id,
                "wrong_interface_rejected": true,
                "repeat_attach_rejected": true,
            } },
            "aliases": [token_alias.0, caller_alias.0, callback_alias.0],
        },
        "readings": [],
    }))
}
