//! Read the payment recipient from the native guest's stored output.

use anyhow::{Context, Result, bail};
use serde_json::{Value, json};
use wasmtime::component::Val;

use super::token_trace;

pub(super) async fn observe(inputs: &Value) -> Result<Value> {
    let execution = token_trace::capture(inputs).await?;
    let [storage] = execution.storage.as_slice() else {
        bail!("expected one native payment output");
    };
    let recipient = storage
        .iter()
        .find_map(|(name, field)| match field {
            Val::S64(value) if name == "recipient" => Some(*value),
            _ => None,
        })
        .context("expected recipient storage in the native payment output")?;
    Ok(json!({
        "end": "final",
        "cells": { "replay": { "PaymentRecipient": { "recipient": recipient } } },
        "readings": [],
    }))
}
