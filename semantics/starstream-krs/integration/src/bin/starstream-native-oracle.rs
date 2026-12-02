//! KINK adapter for the Starstream compiler and Wasmtime.

#[path = "../../../emit-wasm/kink/upstream/native-artifacts.rs"]
mod artifacts;
#[path = "../../../syntax/kink/native-ast.rs"]
mod ast;
#[allow(dead_code, clippy::chunks_exact_to_as_chunks)]
#[path = "../../../../../starstream-runtime/tests/common/mod.rs"]
mod common;
#[path = "../../../typecheck/diagnostics-kink/native-diagnostics.rs"]
mod diagnostics;
#[path = "../../../interpret/kink/upstream/native-embedded-test.rs"]
mod embedded_test;
#[path = "starstream-native-oracle/execution.rs"]
mod execution;
#[path = "../../../syntax/kink/module-graph-upstream/native-module-graph.rs"]
mod module_graph;
#[cfg(feature = "native-ledger-oracle")]
#[path = "starstream-native-oracle/transaction_handoff.rs"]
mod transaction_handoff;
#[path = "../../../typecheck/kink/native-typed-ast.rs"]
mod typed;
#[path = "../../../typecheck/kink/upstream/native-typecheck-snapshot.rs"]
mod typecheck_snapshot;

use std::io;

use serde_json::{Value, json};

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<(), Box<dyn std::error::Error>> {
    let request: Value = serde_json::from_reader(io::stdin().lock())?;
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
    let answer = match std::env::args().nth(1).as_deref() {
        Some("--parse") => ast::parse(inputs)?,
        Some("--parse-acceptance") => ast::acceptance(inputs)?,
        Some("--parse-program-snapshot") => ast::debug_program(inputs)?,
        Some("--check") => execution::check(inputs)?,
        Some("--typed") => typed::observe(inputs)?,
        Some("--typecheck-snapshot") => typecheck_snapshot::observe(inputs)?,
        Some("--module-typecheck-snapshot") => typecheck_snapshot::observe_module(inputs)?,
        Some("--diagnostics") => diagnostics::evaluate(inputs, diagnostics::Observe::Diagnostics)?,
        Some("--graph-check") => diagnostics::evaluate(inputs, diagnostics::Observe::Typecheck)?,
        Some("--module-graph") => module_graph::observe(inputs)?,
        Some("--module-graph-snapshot") => module_graph::snapshot(inputs)?,
        #[cfg(feature = "native-ledger-oracle")]
        Some("--transaction-handoff") => transaction_handoff::observe(inputs).await?,
        #[cfg(not(feature = "native-ledger-oracle"))]
        Some("--transaction-handoff") => json!({
            "end": "could-not-apply",
            "reason": "the transaction handoff observer requires the native-ledger-oracle feature",
            "readings": [],
        }),
        Some("--component-wit") => diagnostics::evaluate(inputs, diagnostics::Observe::ComponentWit)?,
        Some("--core-wasm") => diagnostics::evaluate(inputs, diagnostics::Observe::CoreWasm)?,
        Some("--embedded-test") => embedded_test::evaluate(inputs).await?,
        Some("--graph-run") => execution::run_graph(inputs).await.unwrap_or_else(could_not_apply),
        None => execution::run(inputs).await.unwrap_or_else(could_not_apply),
        Some(mode) => return Err(format!("unknown native oracle mode {mode}").into()),
    };
    serde_json::to_writer(io::stdout().lock(), &answer)?;
    Ok(())
}

fn could_not_apply(error: wasmtime::Error) -> Value {
    json!({"end": "could-not-apply", "reason": format!("{error:#}"), "readings": []})
}
