//! Observe constructor ABI identity and actual traced input words.

use anyhow::{Context, ensure};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_proving_runtime::{Step, constructor_identity};
use starstream_to_wasm::to_kebab_case;

use super::proving_harness::trace_coordination_script;

pub(super) async fn observe(inputs: &Value) -> anyhow::Result<Value> {
    let resource = to_kebab_case(
        inputs["resource"]
            .as_str()
            .context("expected resource name")?,
    );
    let constructor = to_kebab_case(
        inputs["constructor"]
            .as_str()
            .context("expected constructor name")?,
    );
    let script = to_kebab_case(inputs["script"].as_str().context("expected script name")?);
    let mut observations = Vec::new();
    for case in inputs["cases"]
        .as_array()
        .context("expected signature cases")?
    {
        let name = case["name"].as_str().context("expected case name")?;
        let bytes = case["source"]["$hex"]
            .as_str()
            .context("expected Starstream source")?;
        let source = String::from_utf8(hex::decode(bytes)?)?;
        let execution = trace_coordination_script(&source, &script).await?;
        let root = execution
            .instances
            .first()
            .context("expected coordinator trace")?;
        let calls = root
            .steps
            .0
            .iter()
            .filter_map(|step| match step {
                Step::NewUtxo {
                    constructor,
                    arguments,
                } => Some((constructor, arguments)),
                _ => None,
            })
            .collect::<Vec<_>>();
        let [(observed, arguments)] = calls.as_slice() else {
            anyhow::bail!("expected one constructor call in {name}");
        };
        let digest = Sha256::digest(&execution.wasm).into();
        ensure!(
            **observed == constructor_identity(&execution.wasm, &digest, &resource, &constructor)?,
            "observed a different constructor in {name}"
        );
        let identity = constructor_identity(&execution.wasm, &[0; 32], &resource, &constructor)?;
        observations.push(
            json!({"Case": {"name": name, "identity": identity.0, "arguments": arguments.0}}),
        );
    }
    Ok(json!({"end": "final", "cells": { "observations": observations }, "readings": []}))
}
