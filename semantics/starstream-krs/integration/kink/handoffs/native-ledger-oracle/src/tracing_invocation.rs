//! Observe a failed invocation from the native proving-runtime harness.

use anyhow::{Context, Result, bail};
use serde_json::{Value, json};

use super::proving_harness::trace_coordination_script;

pub(super) async fn observe(inputs: &Value) -> Result<Value> {
    let encoded = inputs["source"]["$hex"]
        .as_str()
        .context("expected fixture source bytes")?;
    let source = String::from_utf8(hex::decode(encoded)?)?;
    let script = inputs["script"]
        .as_str()
        .context("expected a script export")?;
    let result = trace_coordination_script(&source, script).await;
    let (failure, completed, cause) = match result {
        Ok(_) => ("", true, String::new()),
        Err(error) => {
            let cause = error.chain().find_map(|cause| {
                let message = cause.to_string();
                message
                    .starts_with("effect not handled: ")
                    .then_some(message)
            });
            let Some(cause) = cause else {
                bail!("unexpected native tracing failure: {error:#}");
            };
            ("unhandled-effect", false, cause)
        }
    };
    Ok(json!({
        "end": "final",
        "cells": { "failure": failure, "trace_completed": completed, "native_cause": cause },
        "readings": [],
    }))
}
