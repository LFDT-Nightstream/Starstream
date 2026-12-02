//! Observe verifier preparation of UTXO and token input storage setters.

use anyhow::{Context, Result, bail};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_proving_runtime::{VerificationProgram, WasmSize, prepare_verification};

use super::{loaded_token_trace::fixture_source, proving_harness::compile_component};

fn export_name(input: &Value) -> Result<&'static str> {
    match input
        .as_str()
        .context("expected a resource declaration name")?
    {
        "Holder" => Ok("holder"),
        "MyToken" => Ok("my-token"),
        name => bail!("unknown fixture declaration {name}"),
    }
}

pub(super) fn observe(inputs: &Value) -> Result<Value> {
    let source = fixture_source(&inputs["source"])?;
    let wasm = compile_component(&source)?;
    let digest = Sha256::digest(&wasm).into();
    let program = VerificationProgram {
        wasm: &wasm,
        contract_digest: &digest,
        coordination_exports: &[],
        is_original_image: true,
        input_utxos: &[(0, export_name(&inputs["utxo"])?.to_owned())],
        input_tokens: &[(0, export_name(&inputs["token"])?.to_owned())],
        new_utxos: &[],
        new_tokens: &[],
    };
    let (admission, reason) = match prepare_verification(&[program], [WasmSize::Large]) {
        Ok(_) => ("Prepared", String::new()),
        Err(error) => {
            let reason = error.to_string();
            if !reason.contains("wrong resource kind") {
                return Err(error
                    .context("expected a storage setter kind rejection")
                    .into());
            }
            ("WrongSetterKind", reason)
        }
    };
    Ok(json!({
        "end": "final",
        "cells": { "admission": admission, "reason": reason },
        "readings": [],
    }))
}
