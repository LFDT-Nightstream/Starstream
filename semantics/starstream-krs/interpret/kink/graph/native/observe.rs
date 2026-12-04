#[path = "../../../../integration/src/bin/starstream-native-oracle/runtime_fixture.rs"]
#[allow(dead_code)]
mod common;

use common::{
    Ctx, ENGINE, NoopContractLookup, cardano_fixture, is_language_trap, scalar_argument,
    scalar_result_reading,
};
use serde::Deserialize;
use serde_json::{Value, json};
use starstream_compiler::{ModuleGraph, typecheck_modules};
use starstream_runtime::Contract;
use starstream_to_wasm::CompileOptions;
use starstream_types::{FileSystem, MemoryFs};
use std::path::{Component as PathPart, Path};
use wasmtime::component::{Component, Val};
use wasmtime::error::Context as _;
use wasmtime::{Store, bail, ensure, format_err};

#[derive(Deserialize)]
struct SourceBundle {
    entry: String,
    files: Vec<(String, String)>,
}

#[derive(Deserialize)]
enum Action {
    CallScript { name: String, arguments: Vec<Value> },
}

fn fixture_path(root: &Path, id: &str) -> wasmtime::Result<std::path::PathBuf> {
    let path = Path::new(id);
    ensure!(
        !id.is_empty()
            && path
                .components()
                .all(|component| matches!(component, PathPart::Normal(_))),
        "invalid source bundle path {id}"
    );
    Ok(root.join(path))
}

fn decode_hex(text: &str) -> wasmtime::Result<Vec<u8>> {
    ensure!(
        text.is_ascii() && text.len().is_multiple_of(2),
        "invalid source hex"
    );
    (0..text.len())
        .step_by(2)
        .map(|offset| u8::from_str_radix(&text[offset..offset + 2], 16).map_err(Into::into))
        .collect()
}

fn finished(outcome: &str, observations: Vec<String>) -> Value {
    json!({ "end": "final", "cells": { "outcome": outcome, "observations": observations }, "readings": [] })
}

fn compile_graph(inputs: &Value) -> wasmtime::Result<Vec<u8>> {
    let source = inputs["source"]["$hex"]
        .as_str()
        .context("expected a paired source bundle")?;
    let bundle: SourceBundle = serde_json::from_slice(&decode_hex(source)?)?;
    let root = Path::new("/fixture");
    let mut files = MemoryFs::new();
    for (id, source) in bundle.files {
        files.insert(fixture_path(root, &id)?, source.into_bytes());
    }
    let entry_path = fixture_path(root, &bundle.entry)?;
    let mut fs = FileSystem::with_vfs(files);
    let (graph, entry) = ModuleGraph::from_entry(&mut fs, &entry_path)
        .map_err(|errors| format_err!("native module graph: {errors:?}"))?;
    let typed = typecheck_modules(&graph, Default::default())
        .map_err(|failure| format_err!("native typecheck: {:?}", failure.errors))?;
    let compiled = CompileOptions {
        check_overflows: inputs["check_overflows"].as_bool().unwrap_or(true),
        ..Default::default()
    }
    .compile_contract(&typed, entry);
    ensure!(
        compiled.errors.is_empty(),
        "native compile: {:?}",
        compiled.errors
    );
    compiled
        .to_component()
        .map(|component| component.to_vec())
        .map_err(|error| format_err!("native component: {error:#}"))
}

#[derive(Clone, Copy)]
enum Scripts {
    Graph,
    Scalar,
}

fn compile_source(inputs: &Value) -> wasmtime::Result<Vec<u8>> {
    let source = inputs["source"]["$hex"]
        .as_str()
        .context("expected paired single-file source")?;
    common::compile_contract(&String::from_utf8(decode_hex(source)?)?)
}

async fn run_scripts(
    wasm: &[u8],
    inputs: &Value,
    scripts: Scripts,
    context: Ctx,
) -> wasmtime::Result<Value> {
    let component = Component::from_binary(&ENGINE, wasm)?;
    let contract = Contract::new(&component, None, NoopContractLookup)?;
    let actions: Vec<Action> = serde_json::from_value(inputs["actions"].clone())?;
    let mut store = Store::new(&ENGINE, context);
    let mut observations = Vec::new();

    for Action::CallScript { name, arguments } in actions {
        let script = contract.get_coordination_script(&to_kebab_case(&name))?;
        let params = script.ty().params();
        let results_count = script.ty().results().len();
        if matches!(scripts, Scripts::Graph) {
            ensure!(
                arguments.is_empty() && params.len() == 0,
                "expected no arguments for script {name}"
            );
            ensure!(results_count == 1, "expected one result for script {name}");
        }
        ensure!(
            arguments.len() == params.len(),
            "wrong arity for script {name}"
        );
        let params = params
            .zip(&arguments)
            .map(|((parameter, ty), value)| {
                scalar_argument(value, ty).with_context(|| {
                    format!("invalid scalar argument {value} for parameter {parameter}")
                })
            })
            .collect::<wasmtime::Result<Vec<_>>>()?;
        let instance = contract.instantiate(&mut store).await?;
        let mut results = vec![Val::Bool(false); results_count];
        let result = instance
            .call_coordination_script(&mut store, &script, params, &mut results)
            .await;
        if let Some(fixture) = &mut store.data_mut().cardano_fixture {
            fixture.append_observations(&mut observations);
        }
        if let Err(error) = result {
            if is_language_trap(&error) {
                return Ok(finished("trap", observations));
            }
            return Err(error);
        }
        let reading = match (scripts, results.as_slice()) {
            (Scripts::Graph, [Val::S64(value)]) => format!("i64:{value}"),
            (Scripts::Graph, _) => bail!("expected i64 result from script {name}"),
            (Scripts::Scalar, []) => "unit".to_owned(),
            (Scripts::Scalar, [value]) => scalar_result_reading(value)
                .with_context(|| format!("unexpected script result: {value:?}"))?,
            (Scripts::Scalar, _) => bail!("unexpected script results: {results:?}"),
        };
        observations.push(format!("script:{name}:{reading}"));
    }

    let context = store.data();
    if let Some(fixture) = &context.cardano_fixture {
        ensure!(
            fixture.replies.is_empty(),
            "unused native Cardano host replies"
        );
    }
    ensure!(
        context.table.is_empty(),
        "runtime resource table is populated"
    );
    ensure!(
        context.starstream.instance_stack.is_empty(),
        "runtime instance stack is populated"
    );
    ensure!(
        context.starstream.effect_stack.is_empty(),
        "runtime effect stack is populated"
    );
    Ok(finished("completed", observations))
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> wasmtime::Result<()> {
    let request: Value = serde_json::from_reader(std::io::stdin().lock())?;
    ensure!(
        request["protocol"] == "kink-implementation/6",
        "unsupported KINK protocol"
    );
    let inputs = &request["inputs"];
    let answer = async {
        let mut context = Ctx::default();
        let mode = std::env::args().nth(1);
        let (wasm, scripts) = match mode.as_deref() {
            Some("--graph-run") => (compile_graph(inputs)?, Scripts::Graph),
            Some("--source-run") => {
                ensure!(
                    inputs["host_replies"].is_null()
                        || inputs["host_replies"].as_array().is_some_and(Vec::is_empty),
                    "source observer requires a host-free input"
                );
                (compile_source(inputs)?, Scripts::Scalar)
            }
            Some("--cardano-run") => {
                context.cardano_fixture = Some(
                    cardano_fixture(inputs)?.context("expected ordered Cardano host replies")?,
                );
                (compile_source(inputs)?, Scripts::Scalar)
            }
            _ => bail!("expected --graph-run, --source-run or --cardano-run"),
        };
        run_scripts(&wasm, inputs, scripts, context).await
    }
    .await
    .unwrap_or_else(|error| {
        json!({
            "end": "could-not-apply", "reason": format!("{error:#}"), "readings": [],
        })
    });
    serde_json::to_writer(std::io::stdout().lock(), &answer)?;
    Ok(())
}

// Private in the target compiler. Reuse its exact host export spelling.
fn to_kebab_case(name: &str) -> String {
    // ^A -> a
    // AB -> ab
    // AbC -> ab-c
    // Ab2 -> ab2
    let mut out = String::with_capacity(name.len());
    let mut prev: Option<char> = None;
    for ch in name.chars() {
        if ch.is_ascii_uppercase() {
            if let Some(p) = prev
                && p.is_ascii_lowercase()
            {
                out.push('-');
            }
            out.push(ch.to_ascii_lowercase());
        } else if ch.is_ascii_alphanumeric() {
            if ch.is_numeric() {
                // WIT doesn't permit segments to start with numbers.
                out.truncate(out.trim_end_matches('-').len());
                if out.is_empty() {
                    out.push('x');
                }
            }
            out.push(ch);
        } else if (ch == '_' || ch == ':' || ch == '-')
            && let Some(l) = out.chars().last()
            && l != '-'
        {
            out.push('-');
        }
        prev = Some(ch);
    }
    out.truncate(out.trim_end_matches('-').len());
    out
}
