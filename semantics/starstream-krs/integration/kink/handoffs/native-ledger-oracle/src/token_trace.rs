//! Capture instance traces and the statement from the native proving harness.

use anyhow::{Context, Result};
use serde_json::{Value, json};

use super::proving_harness::{TracedExecution, trace_coordination_script};

pub(super) async fn capture(inputs: &Value) -> Result<TracedExecution> {
    let read_source = |field: &str| -> Result<String> {
        let encoded = inputs[field]["$hex"]
            .as_str()
            .context("expected token fixture source bytes")?;
        Ok(String::from_utf8(hex::decode(encoded)?)?)
    };
    let source = format!("{}\n{}", read_source("source")?, read_source("extension")?);
    let script = inputs["script"]
        .as_str()
        .context("expected a script export")?;
    Ok(trace_coordination_script(&source, script).await?)
}

pub(super) async fn observe(inputs: &Value) -> Result<Value> {
    let execution = capture(inputs).await?;
    let transaction = &execution.transaction;
    Ok(json!({
        "instances": execution.semantic_traces(),
        "steps": transaction.trace,
        "statement": transaction.statement,
        "coordinators": transaction.coordinators.iter().map(|index| index.0).collect::<Vec<_>>(),
        "utxos": transaction.utxos.iter().map(|index| index.0).collect::<Vec<_>>(),
        "tokens": transaction.tokens.iter().map(|index| index.0).collect::<Vec<_>>(),
    }))
}
