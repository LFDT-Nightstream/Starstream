//! Capture coordinator boundaries from the original native proving runtime path.

use std::collections::HashMap;
use std::path::Path;

use anyhow::{Context, Result, anyhow, ensure};
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_compiler::{ModuleGraph, TypecheckOptions, typecheck_modules};
use starstream_interleaving_spec::{ScriptIdentity, StarstreamValue, Step};
use starstream_proving_runtime::{
    CapturedExecution, WasmTraceSink, build_component_templates, coordination_script_identity,
    decode_captured_execution, enable_tracing, register_tracing_component,
};
use starstream_runtime::{Contract, ContractLookup};
use starstream_types::encode_digest;
use wasmtime::{
    Engine, Store,
    component::{Component, Val},
};

use super::fixture::{FIXTURE_ROOT, load_fixture};
use super::proving_harness::Ctx;

#[derive(Default)]
struct Contracts(HashMap<String, Contract<Ctx>>);

impl ContractLookup<Ctx> for &Contracts {
    fn get_contract(&self, id: &str) -> wasmtime::Result<Contract<Ctx>> {
        self.0
            .get(id)
            .cloned()
            .ok_or_else(|| wasmtime::format_err!("missing contract {id}"))
    }
}

#[derive(serde::Deserialize)]
struct Invocation {
    entry: String,
    export: String,
    arguments: Vec<i64>,
}

async fn execute(
    graph: &ModuleGraph,
    invocation: &Invocation,
) -> Result<(CapturedExecution, HashMap<ScriptIdentity, Value>)> {
    let root = Path::new(FIXTURE_ROOT).join(&invocation.entry);
    let typed = typecheck_modules(graph, TypecheckOptions::default())
        .map_err(|error| anyhow!("native coordinator workspace typecheck: {error:?}"))?;
    let mut config = wasmtime::Config::default();
    starstream_runtime::configure_wasmtime(&mut config);
    let engine = Engine::new(&config)?;
    let mut store = Store::new(&engine, Ctx::default());
    let mut contracts = Contracts::default();
    let mut entry = None;
    let mut identities = HashMap::new();
    for id in typed.contract_entries() {
        let module = graph
            .modules()
            .iter()
            .find(|module| module.id == id)
            .context("expected traced contract to have a source module")?;
        let path = module.abs_path.strip_prefix(FIXTURE_ROOT)?;
        let compiled = starstream_to_wasm::compile_contract(&typed, id);
        ensure!(
            compiled.errors.is_empty(),
            "native coordinator compilation: {:?}",
            compiled.errors
        );
        let wasm = compiled
            .to_component()
            .map_err(|error| anyhow!("{error:?}"))?;
        let hash = typed
            .module(id)
            .export
            .borrow()
            .as_ref()
            .context("expected native contract export metadata")?
            .hash
            .clone();
        let digest = Sha256::digest(&wasm).into();
        let component = Component::from_binary(&engine, &wasm)?;
        let contract = Contract::new(&component, &encode_digest(&digest), &contracts)?;
        let names: Vec<_> = contract.coordination_script_names().collect();
        let templates = build_component_templates(&wasm, &names, &digest)?;
        for name in names {
            let identity = coordination_script_identity(&wasm, &digest, name)?;
            let label = json!({ "Script": { "module": path, "export": name } });
            ensure!(
                identities.insert(identity, label).is_none(),
                "repeated native script identity"
            );
        }
        register_tracing_component(store.data_mut(), &wasm, &templates.bindings)?;
        if module.abs_path == root {
            entry = Some(contract.clone());
        }
        contracts.0.insert(hash, contract);
    }
    enable_tracing(&mut store)?;
    let contract = entry.context("selected native entry contract is unavailable")?;
    let script = contract.get_coordination_script(&invocation.export)?;
    let arguments: Vec<_> = invocation.arguments.iter().copied().map(Val::S64).collect();
    contract
        .instantiate(&mut store)
        .await?
        .call_coordination_script(&mut store, &script, &arguments, [])
        .await?;
    let captured = decode_captured_execution(store.data().wasm_trace_registry(), [])?;
    Ok((captured, identities))
}

fn value_bytes(value: &StarstreamValue) -> Value {
    let bytes = value
        .0
        .iter()
        .flat_map(|word| word.to_le_bytes())
        .collect::<Vec<_>>();
    json!({ "$hex": hex::encode(bytes) })
}

fn effect_bytes(effect: &starstream_interleaving_spec::EffectIdentity) -> Value {
    let bytes = effect
        .0
        .iter()
        .flat_map(|word| word.to_le_bytes())
        .collect::<Vec<_>>();
    json!({ "$hex": hex::encode(bytes) })
}

fn events(steps: &[Step], identities: &HashMap<ScriptIdentity, Value>) -> Result<Vec<Value>> {
    let mut events = Vec::new();
    for step in steps {
        let event = match step {
            Step::CallCoordinator {
                script, arguments, ..
            } => json!({ "Call": {
                "target": identities.get(script).context("unknown called coordinator identity")?,
                "value": value_bytes(arguments),
            } }),
            Step::EnterCall {
                method, arguments, ..
            } => json!({ "Enter": {
                "target": identities.get(method).context("unknown entered coordinator identity")?,
                "value": value_bytes(arguments),
            } }),
            Step::Return { result } => json!({ "Return": { "value": value_bytes(&result.0) } }),
            Step::ReceiveCallResult { result } => {
                json!({ "Receive": { "value": value_bytes(&result.0) } })
            }
            Step::RaiseEffect { effect, arguments } => json!({ "RaiseEffect": {
                "effect": effect_bytes(effect), "value": value_bytes(arguments),
            } }),
            Step::EnterEffectHandler {
                effect, arguments, ..
            } => json!({ "EnterHandler": {
                "effect": effect_bytes(effect), "value": value_bytes(arguments),
            } }),
            Step::ExitEffectHandler { handled, result } => json!({ "ExitHandler": {
                "handled": handled, "value": value_bytes(&result.0),
            } }),
            Step::ResumeEffect { result } => {
                json!({ "ResumeEffect": { "value": value_bytes(&result.0) } })
            }
            Step::BeginExecution { .. }
            | Step::FinalizeCoordinator
            | Step::FinishTransaction
            | Step::PushEffectHandlerFrame { .. }
            | Step::AddEffectHandler { .. }
            | Step::PopEffectHandlerFrame => continue,
            other => return Err(anyhow!("unexpected coordinator fixture step {other:?}")),
        };
        events.push(event);
    }
    Ok(events)
}

fn project(
    execution: &CapturedExecution,
    identities: &HashMap<ScriptIdentity, Value>,
) -> Result<Value> {
    let statement = &execution.transaction.statement.entry;
    let steps = &execution.transaction.trace.0;
    ensure!(
        matches!(steps.first(), Some(Step::BeginExecution { script, arguments, .. })
        if *script == statement.script && *arguments == statement.arguments),
        "native begin does not bind the selected statement"
    );
    ensure!(
        matches!(steps.get(1), Some(Step::EnterCall { method, arguments, .. })
        if *method == statement.script && *arguments == statement.arguments),
        "native root entry differs from the statement"
    );
    ensure!(
        execution.traces.iter().all(|trace| matches!(
            trace.0.first(),
            Some(Step::EnterCall { .. })
        ) && matches!(
            trace.0.last(),
            Some(Step::Return { .. })
        )),
        "a native coordinator trace lacked its entry or return"
    );
    ensure!(
        steps
            .iter()
            .filter(|step| matches!(step, Step::FinalizeCoordinator))
            .count()
            == execution.traces.len(),
        "native finalization count differs from instance count"
    );
    let instances = execution
        .traces
        .iter()
        .map(|trace| {
            events(&trace.0, identities).map(|events| json!({ "Instance": { "events": events } }))
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(json!({ "Run": { "events": events(steps, identities)?, "instances": instances } }))
}

pub(super) async fn observe(inputs: &Value) -> Result<Value> {
    ensure!(
        inputs["workspace"] == true,
        "expected a coordinator workspace"
    );
    let (_, graph) = load_fixture(inputs, Path::new(".")).map_err(|error| anyhow!("{error}"))?;
    let graph =
        graph.map_err(|errors| anyhow!("native coordinator fixture resolution: {errors:?}"))?;
    let invocations: Vec<Invocation> = serde_json::from_value(inputs["invocations"].clone())?;
    ensure!(!invocations.is_empty(), "expected coordinator invocations");
    let mut executions = Vec::new();
    let mut runs = Vec::new();
    for invocation in &invocations {
        let (execution, identities) = execute(&graph, invocation).await?;
        runs.push(project(&execution, &identities)?);
        executions.push(execution);
    }
    if let [direct, imported] = executions.as_slice() {
        let statement = &direct.transaction.statement.entry;
        ensure!(
            imported.transaction.statement.entry.script != statement.script,
            "native caller unexpectedly uses the direct callee identity"
        );
        ensure!(
            imported
                .transaction
                .trace
                .0
                .iter()
                .any(|step| matches!(step,
            Step::CallCoordinator { script, arguments, .. }
                if *script == statement.script && *arguments == statement.arguments)),
            "native imported call differs from direct script identity or arguments"
        );
        ensure!(
            imported.traces.get(1) == direct.traces.first(),
            "native callee instance trace differed from its direct entry trace"
        );
    }
    Ok(json!({ "end": "final", "cells": { "runs": runs }, "readings": [] }))
}
