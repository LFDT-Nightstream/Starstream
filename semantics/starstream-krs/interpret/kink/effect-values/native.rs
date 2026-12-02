//! Effect-value observations from the native tracing harness.

use anyhow::{Context, Result, bail, ensure};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_compiler::{TypecheckOptions, parse_program, typecheck_program};
use starstream_interleaving_spec::{StarstreamValue, Step};
use starstream_proving_runtime::flat_value_root;
use starstream_types::{FunctionKind, Type, TypedDefinition};
use wasmparser::ValType;
use wasmtime::component::Val;

use super::proving_harness::trace_coordination_script;

fn scalar_type(ty: &Type) -> Result<String> {
    match ty {
        Type::Bool => Ok("Bool".into()),
        Type::Int(width) => Ok(format!("{width:?}")),
        other => bail!("expected an effect scalar type, found {other:?}"),
    }
}

fn signature(source: &str) -> Result<Value> {
    let (parsed, errors) = parse_program(source).into_output_errors();
    ensure!(errors.is_empty(), "native parse failed: {errors:?}");
    let checked = typecheck_program(
        &parsed.context("expected parsed effect source")?,
        TypecheckOptions::default(),
    )
    .map_err(|errors| anyhow::anyhow!("native check failed: {errors:?}"))?;
    let effects = checked
        .program
        .definitions
        .iter()
        .filter_map(|definition| match definition {
            TypedDefinition::Abi(abi) => Some(&abi.functions),
            _ => None,
        })
        .flatten()
        .filter(|declaration| declaration.ty.kind == FunctionKind::Raise)
        .collect::<Vec<_>>();
    let [effect] = effects.as_slice() else {
        bail!("expected exactly one declared effect");
    };
    let parameters = effect
        .ty
        .params
        .iter()
        .map(|parameter| scalar_type(&parameter.ty))
        .collect::<Result<Vec<_>>>()?;
    Ok(
        json!({ "Signature": { "parameters": parameters, "result": scalar_type(&effect.ty.result)? } }),
    )
}

fn root(value: &StarstreamValue) -> Value {
    let bytes = value
        .0
        .iter()
        .flat_map(|word| word.to_le_bytes())
        .collect::<Vec<_>>();
    json!({ "$hex": hex::encode(bytes) })
}

fn effect_bytes(words: &[u32; 8]) -> Value {
    let bytes = words
        .iter()
        .flat_map(|word| word.to_le_bytes())
        .collect::<Vec<_>>();
    json!({ "$hex": hex::encode(bytes) })
}

pub(super) async fn observe(inputs: &Value) -> Result<Value> {
    let source = inputs["source"]["$hex"]
        .as_str()
        .context("expected source bytes")?;
    let source = String::from_utf8(hex::decode(source)?)?;
    let script = inputs["script"]
        .as_str()
        .context("expected a script export")?;
    let signature = signature(&source)?;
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

    let effect_steps = traced
        .transaction
        .execution
        .0
        .iter()
        .filter_map(|step| match step {
            Step::RaiseEffect { effect, arguments } => Some(
                json!({ "Raise": { "effect": effect_bytes(&effect.0), "root": root(arguments) } }),
            ),
            Step::EnterEffectHandler {
                effect, arguments, ..
            } => Some(
                json!({ "Enter": { "effect": effect_bytes(&effect.0), "root": root(arguments) } }),
            ),
            Step::ExitEffectHandler { handled, result } => {
                Some(json!({ "Return": { "handled": handled, "root": root(&result.0) } }))
            }
            Step::ResumeEffect { result } => Some(json!({ "Resume": { "root": root(&result.0) } })),
            _ => None,
        })
        .collect::<Vec<_>>();
    let storage = traced
        .storage
        .iter()
        .flatten()
        .filter(|(name, _)| name == "answer")
        .map(|(name, value)| match value {
            Val::S64(value) => Ok(json!({ "Field": { "name": name, "value": value } })),
            _ => bail!("unexpected Wasm storage type for {name}: {value:?}"),
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(json!({
        "end": "final",
        "cells": { "signature": signature, "effect_steps": effect_steps, "final_storage": storage },
        "readings": [],
    }))
}

pub(super) fn encode(inputs: &Value) -> Result<Value> {
    let values = inputs["values"]
        .as_array()
        .context("expected flat value lists")?;
    let roots = values
        .iter()
        .map(|value| {
            let scalars = value.as_array().context("expected flat scalars")?;
            let mut lanes = Vec::with_capacity(scalars.len());
            let mut bits = Vec::with_capacity(scalars.len());
            for scalar in scalars {
                let number: u64 = scalar["bits"]
                    .as_str()
                    .context("expected exact bits")?
                    .parse()?;
                let lane = match scalar["lane"].as_str() {
                    Some("i32") if u32::try_from(number).is_ok() => ValType::I32,
                    Some("i64") => ValType::I64,
                    _ => bail!("invalid bits for physical lane"),
                };
                lanes.push(lane);
                bits.push(number);
            }
            Ok(root(&flat_value_root(&lanes, &bits)))
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(json!({ "roots": roots }))
}
