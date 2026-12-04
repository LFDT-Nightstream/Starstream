//! Effect search order and instance trace facts from the native proving runtime.

use anyhow::{Context, Result, ensure};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_interleaving_spec::Step;

use super::proving_harness::trace_coordination_script;

pub(super) async fn observe(inputs: &Value) -> Result<Value> {
    let source = inputs["source"]["$hex"]
        .as_str()
        .context("expected effect-scope fixture source bytes")?;
    let source = String::from_utf8(hex::decode(source)?)?;
    let script = inputs["script"]
        .as_str()
        .context("expected a script export")?;
    let traced = trace_coordination_script(&source, script).await?;
    if inputs["capture_execution"].as_bool() == Some(true) {
        let execution = &traced.transaction.execution.0;
        ensure!(
            traced.transaction.trace.0.starts_with(execution),
            "native execution diverges from the transaction trace prefix"
        );
        return Ok(json!({
            "source_sha256": hex::encode(Sha256::digest(source.as_bytes())),
            "execution": execution
        }));
    }
    let search_steps = traced
        .transaction
        .execution
        .0
        .iter()
        .filter_map(|step| match step {
            Step::SkipEffectHandler => Some(json!("Skip")),
            Step::EnterEffectHandler { effect, .. } => {
                let bytes: Vec<_> = effect
                    .0
                    .iter()
                    .flat_map(|word| word.to_le_bytes())
                    .collect();
                Some(json!({ "Enter": { "effect": { "$hex": hex::encode(bytes) } } }))
            }
            _ => None,
        })
        .collect::<Vec<_>>();
    let instances = traced.semantic_traces();
    let instance_scope_skips = instances
        .iter()
        .flat_map(|trace| &trace.0)
        .filter(|step| matches!(step, Step::SkipEffectHandler))
        .count();
    Ok(json!({
        "end": "final",
        "cells": {
            "search_steps": search_steps,
            "instances_traced": instances.len(),
            "instance_scope_skips": instance_scope_skips,
        },
        "readings": [],
    }))
}
