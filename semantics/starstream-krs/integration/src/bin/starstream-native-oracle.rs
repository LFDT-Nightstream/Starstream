//! KINK adapter for the Starstream compiler and Wasmtime.

#[path = "../../../emit-wasm/kink/upstream/native-artifacts.rs"]
mod artifacts;
#[path = "../../../syntax/kink/native-ast.rs"]
mod ast;
#[path = "../../../interpret/kink/borrowed-abi/native.rs"]
mod borrowed_abi;
#[path = "../../../typecheck/kink/handoffs/native-checked-graph.rs"]
mod checked_graph;
#[path = "../../../typecheck/diagnostics-kink/native-diagnostics.rs"]
mod diagnostics;
#[path = "../../../typecheck/kink/upstream/diagnostics/disclosure-warnings/native.rs"]
mod disclosure_warnings;
#[path = "../../../interpret/kink/upstream/native-embedded-test.rs"]
mod embedded_test;
#[path = "../../../integration/kink/loaded-token-transfer/native.rs"]
mod attached_token_transfer;
#[path = "../../../interpret/kink/upstream/native-token-load-burn.rs"]
mod token_load_burn;
#[path = "../../../integration/kink/token-host-inputs/native.rs"]
mod token_host_inputs;
#[path = "starstream-native-oracle/execution.rs"]
mod execution;
#[path = "starstream-native-oracle/fixture.rs"]
mod fixture;
#[path = "../../../syntax/kink/module-graph-upstream/native-module-graph.rs"]
mod module_graph;
#[path = "../../../typecheck/kink/name-resolution/module-diagnostics/native.rs"]
mod module_checker_diagnostics;
#[path = "starstream-native-oracle/replay.rs"]
mod replay;
#[allow(dead_code, clippy::chunks_exact_to_as_chunks)]
#[path = "starstream-native-oracle/runtime_fixture.rs"]
mod runtime_fixture;
#[path = "../../../typecheck/kink/native-typed-ast.rs"]
mod typed;
#[path = "../../../typecheck/kink/upstream/native-typecheck-snapshot.rs"]
mod typecheck_snapshot;

use std::io;
use std::path::Path;

use serde_json::{Value, json};

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<(), Box<dyn std::error::Error>> {
    let request: Value = serde_json::from_reader(io::stdin().lock())?;
    let mode = std::env::args().nth(1);
    if mode.as_deref() == Some("--interleave") {
        match replay::interleave(serde_json::from_value(request)?) {
            Ok(result) => serde_json::to_writer(io::stdout().lock(), &result)?,
            Err(starstream_interleaving_spec::interleaver::InterleavingError::InputTokenOwners) => {
                serde_json::to_writer(io::stdout().lock(), &json!({"rejection": "input-token-owners"}))?;
            }
            Err(error) => return Err(error.into()),
        }
        return Ok(());
    }
    if request["protocol"] != "kink-implementation/6" {
        return Err("unsupported KINK implementation protocol".into());
    }
    let inputs = &request["inputs"];
    if inputs["needs_sha256lib"].as_bool().unwrap_or(false) && !diagnostics::prebuilt_sha256lib().is_file() {
        serde_json::to_writer(io::stdout().lock(), &json!({
            "end": "could-not-apply",
            "reason": "the upstream fixture requires a prebuilt sha256lib.wasm",
            "readings": [],
        }))?;
        return Ok(());
    }
    let answer = match mode.as_deref() {
        Some("--parse") => ast::parse(inputs)?,
        Some("--parse-acceptance") => ast::acceptance(inputs)?,
        Some("--parse-program-snapshot") => ast::debug_program(inputs)?,
        Some("--check") => execution::check(inputs)?,
        Some("--check-acceptance") => execution::check_acceptance(inputs)?,
        Some("--checked-linking") => checked_graph::observe(inputs, &Path::new(env!("CARGO_MANIFEST_DIR")).join("../../.."))?,
        Some("--typed") => typed::observe(inputs)?,
        Some("--disclosure-warning-diagnostics") => disclosure_warnings::observe(
            inputs,
            &Path::new(env!("CARGO_MANIFEST_DIR")).join("../../.."),
        )?,
        Some("--typecheck-snapshot") => typecheck_snapshot::observe(inputs)?,
        Some("--module-typecheck-snapshot") => typecheck_snapshot::observe_module(inputs)?,
        Some("--diagnostics") => diagnostics::evaluate(inputs, diagnostics::Observe::Diagnostics)?,
        Some("--graph-check") => diagnostics::evaluate(inputs, diagnostics::Observe::Typecheck)?,
        Some("--module-checker-facts") => module_checker_diagnostics::observe(
            inputs,
            module_checker_diagnostics::Projection::ModuleImports,
        )?,
        Some("--module-recovery-diagnostics") => module_checker_diagnostics::observe(
            inputs,
            module_checker_diagnostics::Projection::ModuleRecovery,
        )?,
        Some("--module-graph") => module_graph::observe(inputs)?,
        Some("--module-graph-snapshot") => module_graph::snapshot(inputs)?,
        Some("--component-wit") => diagnostics::evaluate(inputs, diagnostics::Observe::ComponentWit)?,
        Some("--core-wasm") => diagnostics::evaluate(inputs, diagnostics::Observe::CoreWasm)?,
        Some("--embedded-test") => embedded_test::evaluate(inputs).await?,
        Some("--attached-token-transfer") => attached_token_transfer::evaluate(inputs).await?,
        Some("--token-load-burn") => token_load_burn::evaluate(inputs).await?,
        Some("--token-host-inputs") => token_host_inputs::observe(inputs).await?,
        Some("--component-run") => execution::run_emitted_component(inputs).await.unwrap_or_else(could_not_apply),
        Some("--graph-run") => execution::run_graph(inputs).await.unwrap_or_else(could_not_apply),
        Some("--borrowed-abi") => {
            let source = String::from_utf8(hex::decode(
                inputs["source"]["$hex"].as_str().ok_or("missing consumer source")?,
            )?)?;
            let provider = String::from_utf8(hex::decode(
                inputs["provider"]["$hex"].as_str().ok_or("missing provider source")?,
            )?)?;
            let value = borrowed_abi::value(&source, &provider).await?;
            json!({
                "end": "final",
                "cells": { "outcome": "completed",
                    "guest_outcome": { "Returned": { "ty": "I32", "value": value, "resources": {} } } },
                "readings": [],
            })
        }
        None => execution::run(inputs).await.unwrap_or_else(could_not_apply),
        Some(mode) => return Err(format!("unknown native oracle mode {mode}").into()),
    };
    serde_json::to_writer(io::stdout().lock(), &answer)?;
    Ok(())
}

fn could_not_apply(error: wasmtime::Error) -> Value {
    json!({"end": "could-not-apply", "reason": format!("{error:#}"), "readings": []})
}
