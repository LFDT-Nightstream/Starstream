//! Observe token resource bindings in states of the pinned Quint replay.

use anyhow::{Context, Result, bail, ensure};
use serde::{Deserialize, Deserializer};
use serde_json::{Value, json};
use starstream_interleaving_spec::interleaver::interleave_execution_only;
use starstream_interleaving_spec::{
    QuintError, QuintVerifier, ResourceHandle, Step, StorageKind, Trace, TransactionStatement,
};

use super::{loaded_token_trace, mixed_token_trace};

#[derive(Clone, Copy, Debug, Deserialize, PartialEq, Eq)]
struct ItfId {
    #[serde(rename = "#bigint", deserialize_with = "decode_id")]
    number: u32,
}

fn decode_id<'de, D: Deserializer<'de>>(decoder: D) -> std::result::Result<u32, D::Error> {
    let decimal = String::deserialize(decoder)?;
    decimal.parse().map_err(serde::de::Error::custom)
}

#[derive(Clone, Copy, Debug, Deserialize, PartialEq, Eq)]
#[serde(tag = "tag", content = "value")]
enum Process {
    Coord(ItfId),
    Utxo(ItfId),
    Token(ItfId),
}

const ENTRY: Process = Process::Coord(ItfId { number: 1 });

#[derive(Deserialize, PartialEq, Eq)]
struct ResourceKey {
    holder: Process,
    handle: ItfId,
}

#[derive(Deserialize)]
struct ItfMap<K, V> {
    #[serde(rename = "#map")]
    entries: Vec<(K, V)>,
}

impl<K: PartialEq, V: Copy> ItfMap<K, V> {
    fn get(&self, key: K) -> Option<V> {
        self.entries
            .iter()
            .find_map(|(k, v)| (*k == key).then_some(*v))
    }
}

#[derive(Deserialize)]
struct State {
    curr: Process,
    resource_resolver: ItfMap<ResourceKey, Process>,
    token_owners: ItfMap<Process, Process>,
}

impl State {
    fn resolve(&self, holder: Process, handle: ResourceHandle) -> Option<Process> {
        self.resource_resolver.get(ResourceKey {
            holder,
            handle: ItfId { number: handle.0 },
        })
    }
}

pub(super) async fn observe_native(inputs: &Value) -> Result<Value> {
    if inputs.get("extension").is_some() {
        let capture = mixed_token_trace::capture_loaded(inputs, "confirm-payment", None).await?;
        observe_entry(&capture.transaction.trace, &capture.transaction.statement)
    } else {
        let capture = loaded_token_trace::capture(inputs).await?;
        observe_attachment(&interleave_execution_only(&capture.traces)?)
    }
}

pub(super) fn observe_projection(inputs: &Value) -> Result<Value> {
    if let Some(instances) = inputs.get("instances") {
        let traces: Vec<Trace> = serde_json::from_value(instances.clone())?;
        observe_attachment(&interleave_execution_only(&traces)?)
    } else {
        let trace = serde_json::from_value(inputs["steps"].clone())?;
        let statement = serde_json::from_value(inputs["statement"].clone())?;
        observe_entry(&trace, &statement)
    }
}

fn expect_rejection(
    result: std::result::Result<(), QuintError>,
    step: usize,
    change: &str,
) -> Result<()> {
    match result {
        Err(QuintError::RejectedStep { index, .. }) if index == step => Ok(()),
        Err(error) => {
            Err(error).with_context(|| format!("{change}: expected rejection at step {step}"))
        }
        Ok(()) => bail!("{change}: Quint accepted the changed trace"),
    }
}

fn observe_entry(trace: &Trace, statement: &TransactionStatement) -> Result<Value> {
    let verifier = QuintVerifier::new()?;
    let states: Vec<State> = verifier.transaction_step_states(trace, statement)?;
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
    let (load, token_alias) = trace
        .0
        .iter()
        .enumerate()
        .find_map(|(index, step)| match step {
            Step::SetStorage {
                kind: StorageKind::Token { .. },
                entry_handle,
                ..
            } => Some((index, *entry_handle)),
            _ => None,
        })
        .context("missing token storage setter")?;

    let state = &states[load];
    let (Some(utxo @ Process::Utxo(utxo_id)), Some(token @ Process::Token(token_id))) = (
        state.resolve(ENTRY, utxo_alias),
        state.resolve(ENTRY, token_alias),
    ) else {
        bail!("input setters did not bind the UTXO and token to the entry coordinator");
    };
    ensure!(
        state.token_owners.get(token) == Some(utxo),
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
        verifier.verify_transaction(&changed, statement),
        entry + 1,
        "attach an owned input token",
    )?;

    Ok(json!({
        "end": "final",
        "cells": {
            "bindings": { "Input": {
                "utxo": utxo_id.number,
                "token": token_id.number,
                "owner": utxo_id.number,
                "owned_attach_rejected": true,
            } },
            "aliases": [utxo_alias.0, token_alias.0],
        },
        "readings": [],
    }))
}

fn observe_attachment(trace: &Trace) -> Result<Value> {
    let verifier = QuintVerifier::new()?;
    let states: Vec<State> = verifier.execution_step_states(trace)?;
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
    let (Some(token @ Process::Token(token_id)), Some(utxo @ Process::Utxo(utxo_id))) = (
        states[attach].resolve(ENTRY, token_alias),
        states[attach].resolve(ENTRY, caller_alias),
    ) else {
        bail!("attachment did not resolve its two coordinator handles");
    };
    let callback = &states[entered];
    ensure!(
        callback.curr == token && callback.token_owners.get(token) == Some(utxo),
        "the attachment owner was absent when the token callback entered"
    );
    let Some(callback_utxo @ Process::Utxo(callback_id)) = callback.resolve(token, *callback_alias)
    else {
        bail!("the callback destination handle is unbound");
    };
    ensure!(
        callback_utxo == utxo && states[received].token_owners.get(token) == Some(utxo),
        "attachment destination and owner did not agree across the callback"
    );

    let mut wrong_interface = trace.clone();
    let Step::EnterAttach { token_type_id, .. } = &mut wrong_interface.0[entered] else {
        unreachable!("callback entry was selected above");
    };
    *token_type_id ^= 1;
    expect_rejection(
        verifier.verify(&wrong_interface),
        entered,
        "wrong attachment interface",
    )?;
    let mut repeated = trace.clone();
    repeated.0.insert(received + 1, trace.0[attach].clone());
    expect_rejection(
        verifier.verify(&repeated),
        received + 1,
        "repeat the completed attachment",
    )?;

    Ok(json!({
        "end": "final",
        "cells": {
            "bindings": { "Attachment": {
                "token": token_id.number,
                "owner": utxo_id.number,
                "callback_destination": callback_id.number,
                "wrong_interface_rejected": true,
                "repeat_attach_rejected": true,
            } },
            "aliases": [token_alias.0, caller_alias.0, callback_alias.0],
        },
        "readings": [],
    }))
}
