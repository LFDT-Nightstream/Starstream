//! Execute the same typed driver actions against a compiled Starstream component.

use std::collections::HashMap;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::path::{Component as PathPart, Path};
use std::sync::{Arc, Mutex};

use super::runtime_fixture::{CardanoFixture, Ctx, ENGINE, UtxoCtx, method_hash};
use serde::Deserialize;
use serde_json::{Value, json};
use sha2::{Digest, Sha256};
use starstream_compiler::typecheck::TypeErrorKind;
use starstream_compiler::{ModuleGraph, parse_program, typecheck_modules, typecheck_program};
use starstream_runtime::{Contract, ContractInstance, ContractLookup, Utxo, UtxoExport, get_coordination_script_instance_import};
use starstream_to_wasm::{CompileOptions, CompileResult, to_kebab_case};
use starstream_types::{FileSystem, MemoryFs, Type as StarType, TypedProgram, UnaryOp, encode_digest};
use wasmtime::component::{Component, Resource, ResourceAny, Val, types::Type};
use wasmtime::error::Context as _;
use wasmtime::{Store, Trap, bail, ensure, format_err};

type NativeUtxo = Utxo<Arc<Mutex<UtxoCtx>>>;

#[derive(Deserialize)]
enum Action {
    CallScript {
        name: String,
        arguments: Vec<Value>,
    },
    RunTests,
    Construct {
        handle: String,
        resource: String,
        constructor: String,
        arguments: Vec<Value>,
    },
    Call {
        handle: String,
        method: String,
        arguments: Vec<i64>,
    },
    Inspect {
        handle: String,
        field: String,
    },
    InspectLifecycle {
        handle: String,
    },
    CheckMethod {
        handle: String,
        method: String,
    },
    Save {
        handle: String,
        snapshot: String,
    },
    Reload {
        snapshot: String,
        handle: String,
    },
    Release {
        handle: String,
    },
}

pub(super) async fn run(inputs: &Value) -> wasmtime::Result<Value> {
    let source = if let Some(provider) = inputs["source"]["$hex"]
        .as_str()
        .filter(|file| !file.is_empty())
    {
        String::from_utf8(hex::decode(provider)?)?
    } else {
        inputs["pgm"]["$text"]
            .as_str()
            .context("expected Starstream source or a source file paired with the typed image")?
            .to_owned()
    };
    let compiled = match compile(&source, options(inputs)) {
        Ok(compiled) => compiled,
        Err(answer) => return Ok(answer),
    };
    run_component(compiled, inputs).await
}

#[derive(Deserialize)]
struct SourceBundle {
    entry: String,
    files: Vec<(String, String)>,
}

pub(super) async fn run_graph(inputs: &Value) -> wasmtime::Result<Value> {
    let source = inputs["source"]["$hex"].as_str().context("expected a paired source bundle")?;
    let bundle: SourceBundle = serde_json::from_slice(&hex::decode(source)?)?;
    let root = Path::new("/fixture");
    let mut files = MemoryFs::new();
    for (id, source) in bundle.files {
        files.insert(fixture_path(root, &id)?, source.into_bytes());
    }
    let entry_path = fixture_path(root, &bundle.entry)?;
    let mut fs = FileSystem::with_vfs(files);
    if inputs["workspace"].as_bool().unwrap_or(false) {
        return run_workspace(inputs, root, &entry_path, &mut fs).await;
    }
    let (graph, entry) = match ModuleGraph::from_entry(&mut fs, &entry_path) {
        Ok(graph) => graph,
        Err(errors) => return Ok(rejection(format!("{errors:?}"))),
    };
    let typed = match typecheck_modules(&graph, Default::default()) {
        Ok(typed) => typed,
        Err(failure) => return Ok(rejection(format!("{:?}", failure.errors))),
    };
    let compiled = match compile_result(|| options(inputs).compile_contract(&typed, entry)) {
        Ok(compiled) => compiled,
        Err(answer) => return Ok(answer),
    };
    run_component(compiled, inputs).await
}

async fn run_workspace(inputs: &Value, root: &Path, entry_path: &Path, fs: &mut FileSystem) -> wasmtime::Result<Value> {
    let graph = match ModuleGraph::from_workspace(fs, root) {
        Ok(graph) => graph,
        Err(errors) => return Ok(rejection(format!("{errors:?}"))),
    };
    let typed = match typecheck_modules(&graph, Default::default()) {
        Ok(typed) => typed,
        Err(failure) => return Ok(rejection(format!("{:?}", failure.errors))),
    };
    let mut dependencies = Dependencies::default();
    for entry in typed.contract_entries() {
        let compiled = match compile_result(|| options(inputs).compile_contract(&typed, entry)) {
            Ok(compiled) => compiled,
            Err(answer) => return Ok(answer),
        };
        let wasm = compiled.to_component().map_err(|error| format_err!("failed to build a Wasm component: {error:#}"))?;
        if typed.module(entry).abs_path == entry_path {
            return execute_component(&wasm, inputs, &dependencies).await;
        }
        dependencies.insert(&wasm)?;
    }
    bail!("no contract entry at {}", entry_path.display());
}

fn fixture_path(root: &Path, id: &str) -> wasmtime::Result<std::path::PathBuf> {
    let path = Path::new(id);
    ensure!(
        !id.is_empty() && path.components().all(|component| matches!(component, PathPart::Normal(_))),
        "invalid source bundle path {id}"
    );
    Ok(root.join(path))
}

fn options(inputs: &Value) -> CompileOptions {
    CompileOptions {
        check_overflows: inputs["check_overflows"].as_bool().unwrap_or(true),
        ..Default::default()
    }
}

fn cardano_fixture(inputs: &Value) -> wasmtime::Result<Option<CardanoFixture>> {
    let Some(entries) = inputs["host_replies"].as_array().filter(|entries| !entries.is_empty()) else {
        return Ok(None);
    };
    let mut fixture = CardanoFixture::default();
    for (index, entry) in entries.iter().enumerate() {
        let reply = &entry["Result"];
        ensure!(reply["id"].as_u64() == Some(index as u64), "fixture response IDs must follow request order");
        fixture.replies.push_back(reply["value"].as_i64().context("expected an i64 Cardano response")?);
    }
    Ok(Some(fixture))
}

async fn run_component(compiled: CompileResult, inputs: &Value) -> wasmtime::Result<Value> {
    let wasm = compiled
        .to_component()
        .map_err(|error| format_err!("failed to build a Wasm component: {error:#}"))?;
    execute_component(&wasm, inputs, &Dependencies::default()).await
}

pub(super) async fn run_emitted_component(inputs: &Value) -> wasmtime::Result<Value> {
    let encoded = inputs["component"]["$hex"].as_str().context("expected a Wasm component")?;
    let mut dependencies = Dependencies::default();
    if let Some(components) = inputs["dependencies"].as_array() {
        for component in components {
            let encoded = component["$hex"].as_str().context("expected a Wasm dependency")?;
            dependencies.insert(&hex::decode(encoded)?)?;
        }
    }
    execute_component(&hex::decode(encoded)?, inputs, &dependencies).await
}

#[derive(Default)]
struct Dependencies(HashMap<String, Contract<Ctx>>);

impl Dependencies {
    fn insert(&mut self, wasm: &[u8]) -> wasmtime::Result<()> {
        let digest = encode_digest(&Sha256::digest(wasm).into());
        let component = Component::from_binary(&ENGINE, wasm)?;
        let contract = Contract::new(&component, Some(&digest), &*self)?;
        self.0.insert(digest, contract);
        Ok(())
    }
}

#[derive(Debug)]
struct MissingDependency(String);

impl std::fmt::Display for MissingDependency {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "component {} is unavailable", self.0)
    }
}

impl std::error::Error for MissingDependency {}

impl ContractLookup<Ctx> for &Dependencies {
    fn get_contract(&self, external_id: &str) -> wasmtime::Result<Contract<Ctx>> {
        match self.0.get(external_id) {
            Some(contract) => Ok(contract.clone()),
            None => Err(MissingDependency(external_id.to_owned()).into()),
        }
    }
}

async fn execute_component(wasm: &[u8], inputs: &Value, dependencies: &Dependencies) -> wasmtime::Result<Value> {
    let actions: Vec<Action> = inputs
        .get("actions")
        .map(|actions| serde_json::from_value(actions.clone()))
        .transpose()?
        .unwrap_or_default();
    let component = Component::from_binary(&ENGINE, wasm)?;
    let observe = inputs["observe_linkage"].as_bool().unwrap_or(false);
    let omit = inputs["omit_dependencies"].as_bool().unwrap_or(false);
    let empty = Dependencies::default();
    let dependencies = if omit { &empty } else { dependencies };
    let ty = component.component_type();
    let mut observations = Vec::new();
    if observe && let Some(imports) = get_coordination_script_instance_import(&ENGINE, &ty) {
        for import in imports.coordination_scripts() {
            let import = import?;
            let parameters: Vec<_> = import.ty.params().map(|(name, ty)| format!("{name}:{ty:?}")).collect();
            let results: Vec<_> = import.ty.results().map(|ty| format!("{ty:?}")).collect();
            let bound = dependencies.0.contains_key(import.external_id);
            observations.push(format!("link:{}:({})->({}):{bound}", import.name, parameters.join(","), results.join(",")));
        }
        observations.sort();
    }
    let test_exports = ty.exports(&ENGINE).filter_map(|(name, export)| export.external_id
        .and_then(|id| id.strip_prefix("starstream:test:"))
        .map(|description| (name.to_owned(), description.to_owned()))).collect();
    let contract = match Contract::new(&component, None, dependencies) {
        Ok(contract) => contract,
        Err(error) if observe && error.downcast_ref::<MissingDependency>().is_some() => return Ok(json!({
            "end": "final", "cells": { "outcome": "unlinked", "observations": observations }, "readings": [],
        })),
        Err(error) => return Err(error),
    };
    let mut driver = Driver {
        contract,
        primary_store: Store::new(&ENGINE, Ctx {
            cardano_fixture: cardano_fixture(inputs)?,
            ..Ctx::default()
        }),
        next_identity: 0,
        live: HashMap::new(),
        snapshots: HashMap::new(),
        observations,
        test_exports,
    };
    let outcome = driver.run(actions).await?;
    Ok(json!({
        "end": "final",
        "cells": {"outcome": outcome, "observations": driver.observations},
        "readings": [],
    }))
}

struct Driver {
    contract: Contract<Ctx>,
    primary_store: Store<Ctx>,
    next_identity: usize,
    live: HashMap<String, Live>,
    snapshots: HashMap<String, Snapshot>,
    observations: Vec<String>,
    test_exports: Vec<(String, String)>,
}

struct Live {
    id: usize,
    export: UtxoExport,
    fresh_store: Option<Store<Ctx>>,
    utxo: NativeUtxo,
    context_rep: u32,
}

struct Snapshot {
    export: UtxoExport,
    storage: Vec<(String, Val)>,
    methods: Vec<(u64, u64, u64, u64)>,
}

impl Driver {
    async fn run(&mut self, actions: Vec<Action>) -> wasmtime::Result<&'static str> {
        for action in actions {
            if let Err(error) = self.step(action).await {
                if is_language_trap(&error) {
                    return Ok("trap");
                }
                return Err(error);
            }
        }
        for (_, instance) in self.live.drain() {
            instance.release(&mut self.primary_store).await?;
        }
        ensure_runtime_cleanup(self.primary_store.data())?;
        Ok("completed")
    }

    async fn step(&mut self, action: Action) -> wasmtime::Result<()> {
        match action {
            Action::RunTests => {
                for (name, description) in &self.test_exports {
                    let script = self.contract.get_coordination_script(name)?;
                    let store = &mut self.primary_store;
                    let instance = self.contract.instantiate(&mut *store).await?;
                    instance.call_coordination_script(&mut *store, &script, &[], &mut []).await?;
                    self.observations.push(format!("test:starstream:test:{description}:unit"));
                }
            }
            Action::CallScript { name, arguments } => {
                let script = self
                    .contract
                    .get_coordination_script(&to_kebab_case(&name))?;
                let params = script.ty().params();
                ensure!(
                    arguments.len() == params.len(),
                    "wrong arity for script {name}"
                );
                let params = params
                    .zip(&arguments)
                    .map(|((name, ty), value)| argument(value, name, ty))
                    .collect::<wasmtime::Result<Vec<_>>>()?;
                let store = &mut self.primary_store;
                let instance = self.contract.instantiate(&mut *store).await?;
                let mut results = vec![Val::Bool(false); script.ty().results().len()];
                let result = instance
                    .call_coordination_script(&mut *store, &script, params, &mut results)
                    .await;
                if let Some(fixture) = &mut store.data_mut().cardano_fixture {
                    self.observations.extend(fixture.calls.drain(..)
                        .map(|name| format!("host:starstream:std/cardano:{name}")));
                }
                result?;
                let reading = match results.as_slice() {
                    [] => "unit".to_owned(),
                    [value] => result_reading(value)?,
                    _ => bail!("unexpected script result: {results:?}"),
                };
                self.observations.push(format!("script:{name}:{reading}"));
            }
            Action::Construct {
                handle,
                resource,
                constructor,
                arguments,
            } => {
                self.require_unused(&handle)?;
                let export = self.contract.get_utxo(&to_kebab_case(&resource))?;
                let entry = format!("[static]utxo.{}", to_kebab_case(&constructor));
                let constructor = self.contract.get_utxo_main(&export, &entry)?;
                let store = &mut self.primary_store;
                let (instance, context, input, rep) =
                    instantiate(&self.contract, store, UtxoCtx::default()).await?;
                let parameters = constructor.ty().params().skip(1);
                ensure!(
                    arguments.len() == parameters.len(),
                    "wrong arity for constructor {entry}"
                );
                let args = parameters
                    .zip(&arguments)
                    .map(|((name, ty), value)| argument(value, name, ty))
                    .collect::<wasmtime::Result<Vec<_>>>()?;
                let params = std::iter::once(Val::Resource(input))
                    .chain(args)
                    .collect::<Vec<_>>();
                let utxo = instance
                    .call_utxo_main(store, &export, &constructor, context, params)
                    .await?;
                self.record_new(handle, export, None, utxo, rep)?;
            }
            Action::Call {
                handle,
                method,
                arguments,
            } => {
                self.call(&handle, &method, arguments.into_iter().map(Val::S64))
                    .await?
            }
            Action::Inspect { handle, field } => {
                let instance = self.live.get_mut(&handle).context("unknown handle")?;
                let reading = instance
                    .inspect(&mut self.primary_store, &handle, &field)
                    .await?;
                self.observations.push(reading);
            }
            Action::InspectLifecycle { handle } => {
                let instance = self.live.get_mut(&handle).context("unknown handle")?;
                let storage = instance.storage(&mut self.primary_store).await?;
                let (lifecycle, point) = instance.lifecycle(&storage)?;
                self.observations.push(format!(
                    "lifecycle:{handle}:{}:{lifecycle}:{point}",
                    instance.id
                ));
            }
            Action::CheckMethod { handle, method } => {
                let instance = self.live.get(&handle).context("unknown handle")?;
                let available = instance.implements(&method);
                self.observations
                    .push(format!("method:{handle}:{method}:{available}"));
            }
            Action::Save { handle, snapshot } => {
                ensure!(
                    !self.snapshots.contains_key(&snapshot),
                    "duplicate snapshot"
                );
                let instance = self.live.get_mut(&handle).context("unknown handle")?;
                let saved = instance.save(&mut self.primary_store).await?;
                self.snapshots.insert(snapshot, saved);
            }
            Action::Reload { snapshot, handle } => {
                self.require_unused(&handle)?;
                let saved = self.snapshots.get(&snapshot).context("unknown snapshot")?;
                let storage = saved.export.storage().context("expected UTXO storage")?;
                // The host owns advertised methods. The ledger restores them
                // from the snapshot before calling the component's storage setter.
                let mut store = Store::new(&ENGINE, Ctx::default());
                let (instance, context, resource, rep) = instantiate(
                    &self.contract,
                    &mut store,
                    UtxoCtx {
                        methods: saved.methods.clone(),
                        ..UtxoCtx::default()
                    },
                )
                .await?;
                let utxo = instance
                    .load_utxo(
                        &mut store,
                        &saved.export,
                        storage,
                        context,
                        [Val::Resource(resource), Val::Record(saved.storage.clone())],
                    )
                    .await?;
                self.record_new(handle, saved.export.clone(), Some(store), utxo, rep)?;
            }
            Action::Release { handle } => {
                self.live
                    .remove(&handle)
                    .context("unknown handle")?
                    .release(&mut self.primary_store)
                    .await?;
            }
        }
        Ok(())
    }

    fn require_unused(&self, handle: &str) -> wasmtime::Result<()> {
        ensure!(!self.live.contains_key(handle), "duplicate handle {handle}");
        Ok(())
    }

    fn record_new(
        &mut self,
        handle: String,
        export: UtxoExport,
        fresh_store: Option<Store<Ctx>>,
        utxo: NativeUtxo,
        context_rep: u32,
    ) -> wasmtime::Result<()> {
        if fresh_store.is_none() {
            ensure!(
                self.live
                    .values()
                    .filter(|live| live.fresh_store.is_none())
                    .all(|live| live.utxo.resource() != utxo.resource()),
                "two live UTXOs in the same store have the same native handle"
            );
        }
        let id = self.next_identity;
        self.next_identity += 1;
        self.live.insert(
            handle,
            Live {
                id,
                export,
                fresh_store,
                utxo,
                context_rep,
            },
        );
        Ok(())
    }

    async fn call(
        &mut self,
        handle: &str,
        method: &str,
        args: impl IntoIterator<Item = Val>,
    ) -> wasmtime::Result<()> {
        let instance = self.live.get_mut(handle).context("unknown handle")?;
        ensure!(
            instance.implements(method),
            "method {method} is unavailable"
        );
        let name = format!("[method]utxo.{}", to_kebab_case(method));
        let method = self.contract.get_utxo_method(&instance.export, &name)?;
        let mut results = vec![Val::Bool(false); method.ty().results().len()];
        let params = std::iter::once(Val::Resource(instance.utxo.resource()))
            .chain(args)
            .collect::<Vec<_>>();
        let store = instance
            .fresh_store
            .as_mut()
            .unwrap_or(&mut self.primary_store);
        instance
            .utxo
            .call_method(store, &method, params, &mut results)
            .await?;
        match results.as_slice() {
            [] => {}
            [Val::S64(value)] => self
                .observations
                .push(format!("result:{}:{value}", instance.id)),
            _ => bail!("unexpected lifecycle method result: {results:?}"),
        }
        Ok(())
    }
}

impl Live {
    async fn storage(&mut self, primary: &mut Store<Ctx>) -> wasmtime::Result<Vec<(String, Val)>> {
        let storage = self.export.storage().context("expected UTXO storage")?;
        let store = self.fresh_store.as_mut().unwrap_or(primary);
        self.utxo.storage(storage).call_get(store).await
    }

    async fn inspect(
        &mut self,
        primary: &mut Store<Ctx>,
        handle: &str,
        field: &str,
    ) -> wasmtime::Result<String> {
        let storage = self.storage(primary).await?;
        let abi_field = to_kebab_case(field);
        let Some((_, Val::S64(value))) = storage.iter().find(|(name, _)| name == &abi_field) else {
            bail!("expected an i64 storage field {field}");
        };
        let (lifecycle, point) = self.lifecycle(&storage)?;
        Ok(format!(
            "state:{handle}:{}:{lifecycle}:{point}:{field}:{value}",
            self.id
        ))
    }

    fn lifecycle(&self, storage: &[(String, Val)]) -> wasmtime::Result<(&'static str, i32)> {
        if self.utxo.context().lock().unwrap().dropped {
            return Ok(("retired", 0));
        }
        let Some((_, Val::S32(point))) = storage.iter().find(|(name, _)| name == "yield") else {
            bail!("expected the Wasm continuation's yield index");
        };
        Ok(("suspended", *point))
    }

    fn implements(&self, method: &str) -> bool {
        let context = self.utxo.context().lock().unwrap();
        context.methods.contains(&method_hash(method))
    }

    async fn save(&mut self, primary: &mut Store<Ctx>) -> wasmtime::Result<Snapshot> {
        let storage = self.storage(primary).await?;
        let context = self.utxo.context().lock().unwrap();
        ensure!(!context.dropped, "cannot save a retired UTXO");
        Ok(Snapshot {
            export: self.export.clone(),
            storage,
            methods: context.methods.clone(),
        })
    }

    async fn release(self, primary: &mut Store<Ctx>) -> wasmtime::Result<()> {
        let Self {
            utxo,
            mut fresh_store,
            context_rep,
            ..
        } = self;
        let is_fresh_store = fresh_store.is_some();
        let store = fresh_store.as_mut().unwrap_or(primary);
        let context = Arc::clone(utxo.context());
        utxo.drop(&mut *store).await?;
        // The coroutine normally disposes of its context on retirement. An
        // explicit driver release of a suspension disposes of it here.
        if !context.lock().unwrap().dropped {
            store
                .data_mut()
                .table
                .delete(Resource::<Arc<Mutex<UtxoCtx>>>::new_own(context_rep))?;
        }
        if is_fresh_store {
            ensure_runtime_cleanup(store.data())?;
        }
        Ok(())
    }
}

async fn instantiate(
    contract: &Contract<Ctx>,
    store: &mut Store<Ctx>,
    context: UtxoCtx,
) -> wasmtime::Result<(ContractInstance, Arc<Mutex<UtxoCtx>>, ResourceAny, u32)> {
    // Each component instance keeps its UTXO storage and continuation in globals.
    let context = Arc::new(Mutex::new(context));
    let resource = store.data_mut().table.push(Arc::clone(&context))?;
    let rep = resource.rep();
    let resource = resource.try_into_resource_any(&mut *store)?;
    let instance = contract.instantiate(store).await?;
    Ok((instance, context, resource, rep))
}

pub(super) fn check(inputs: &Value) -> wasmtime::Result<Value> {
    let source = inputs["pgm"]["$text"]
        .as_str()
        .context("expected Starstream source in inputs.pgm")?;
    Ok(match typecheck(source) {
        Ok(_) => json!({"end": "final", "cells": {}, "readings": []}),
        Err(answer) => answer,
    })
}

pub(super) fn check_acceptance(inputs: &Value) -> wasmtime::Result<Value> {
    let answer = check(inputs)?;
    Ok(json!({"end": answer["end"], "readings": []}))
}

pub(super) fn typecheck(source: &str) -> Result<TypedProgram, Value> {
    let parsed = parse_program(source);
    if parsed.has_errors() {
        return Err(rejection(format!("{:?}", parsed.errors())));
    }
    let program = parsed
        .program()
        .ok_or_else(|| rejection("parser produced no program".into()))?;
    typecheck_program(program, Default::default())
        .map_err(|failure| {
            let mut answer = rejection(format!("{:?}", failure.errors));
            if let [error] = failure.errors.as_slice() {
                let reason = match &**error {
                    TypeErrorKind::UnknownName { .. } => Some("unbound-name"),
                    TypeErrorKind::GeneralMismatch { .. }
                    | TypeErrorKind::AssignmentMismatch { .. }
                    | TypeErrorKind::BinaryOperandMismatch { .. }
                    | TypeErrorKind::PatternTupleMismatch { .. } => Some("type-mismatch"),
                    TypeErrorKind::ConditionNotBool { .. } => Some("condition-not-bool"),
                    TypeErrorKind::LiteralOutOfRange { .. } => Some("literal-out-of-range"),
                    TypeErrorKind::AssignmentToImmutable { .. } => Some("immutable-assignment"),
                    TypeErrorKind::ExplicitDisclosureRequiredForPublicBinding { .. } => {
                        Some("explicit-disclosure-required")
                    }
                    TypeErrorKind::Redeclaration { .. } => Some("duplicate-local"),
                    TypeErrorKind::NonExhaustiveMatch { .. } => Some("non-exhaustive-match"),
                    TypeErrorKind::UnreachablePattern => Some("unreachable-pattern"),
                    TypeErrorKind::LetElseDoesNotDiverge => Some("let-else-fallthrough"),
                    TypeErrorKind::UnaryMismatch {
                        op: UnaryOp::Negate,
                        found: StarType::Int(width),
                    } if !width.is_signed() => Some("unsigned-negation"),
                    _ => None,
                };
                if let Some(reason) = reason {
                    answer["refused"] = json!({"end": "crate::source_rejected", "reason": reason});
                }
            }
            answer
        })
        .map(|typed| typed.program)
}

fn compile(source: &str, options: CompileOptions) -> Result<CompileResult, Value> {
    let typed = typecheck(source)?;
    compile_result(|| options.compile(&typed))
}

fn compile_result(compile: impl FnOnce() -> CompileResult) -> Result<CompileResult, Value> {
    let compiled = catch_unwind(AssertUnwindSafe(compile)).map_err(|panic| {
        let message = panic
            .downcast_ref::<String>()
            .map(String::as_str)
            .or_else(|| panic.downcast_ref::<&str>().copied())
            .unwrap_or("non-string panic");
        rejection(format!("native code generation panicked: {message}"))
    })?;
    if !compiled.errors.is_empty() {
        return Err(rejection(format!("{:?}", compiled.errors)));
    }
    Ok(compiled)
}

fn rejection(message: String) -> Value {
    json!({"end": "rejected", "message": message, "readings": []})
}

fn result_reading(value: &Val) -> wasmtime::Result<String> {
    Ok(match value {
        Val::S8(value) => format!("i8:{value}"),
        Val::S16(value) => format!("i16:{value}"),
        Val::S32(value) => format!("i32:{value}"),
        Val::S64(value) => format!("i64:{value}"),
        Val::U8(value) => format!("u8:{value}"),
        Val::U16(value) => format!("u16:{value}"),
        Val::U32(value) => format!("u32:{value}"),
        Val::U64(value) => format!("u64:{value}"),
        Val::Bool(value) => format!("bool:{value}"),
        Val::Tuple(values) => {
            let members = values
                .iter()
                .map(result_reading)
                .collect::<wasmtime::Result<Vec<_>>>()?;
            format!("tuple:[{}]", members.join(","))
        }
        _ => bail!("unexpected script result: {value:?}"),
    })
}

fn argument(value: &Value, parameter: &str, ty: Type) -> wasmtime::Result<Val> {
    if let Type::Tuple(tuple) = &ty {
        let members = value["Tuple"]["members"]
            .as_array()
            .with_context(|| format!("invalid tuple argument {value} for parameter {parameter}"))?;
        let types = tuple.types();
        ensure!(
            members.len() == types.len(),
            "wrong tuple arity for parameter {parameter}"
        );
        return members
            .iter()
            .zip(types)
            .map(|(member, ty)| argument(member, parameter, ty))
            .collect::<wasmtime::Result<_>>()
            .map(Val::Tuple);
    }
    if let Type::Record(record) = &ty {
        let values = value["Record"]["fields"]
            .as_array()
            .with_context(|| format!("invalid record argument {value} for parameter {parameter}"))?;
        let fields = record.fields();
        ensure!(
            values.len() == fields.len(),
            "wrong record arity for parameter {parameter}"
        );
        return values
            .iter()
            .zip(fields)
            .map(|(value, field)| {
                Ok((field.name.to_owned(), argument(value, field.name, field.ty)?))
            })
            .collect::<wasmtime::Result<_>>()
            .map(Val::Record);
    }
    match ty {
        Type::Bool => value.as_bool().map(Val::Bool),
        Type::S8 => value
            .as_i64()
            .and_then(|value| i8::try_from(value).ok())
            .map(Val::S8),
        Type::S16 => value
            .as_i64()
            .and_then(|value| i16::try_from(value).ok())
            .map(Val::S16),
        Type::S32 => value
            .as_i64()
            .and_then(|value| i32::try_from(value).ok())
            .map(Val::S32),
        Type::U8 => value
            .as_u64()
            .and_then(|value| u8::try_from(value).ok())
            .map(Val::U8),
        Type::U16 => value
            .as_u64()
            .and_then(|value| u16::try_from(value).ok())
            .map(Val::U16),
        Type::U32 => value
            .as_u64()
            .and_then(|value| u32::try_from(value).ok())
            .map(Val::U32),
        Type::S64 => value.as_i64().map(Val::S64),
        Type::U64 => value
            .as_u64()
            .or_else(|| value["$int"].as_str()?.parse().ok())
            .map(Val::U64),
        _ => None,
    }
    .with_context(|| format!("invalid argument {value} for parameter {parameter} of type {ty:?}"))
}

fn ensure_runtime_cleanup(context: &Ctx) -> wasmtime::Result<()> {
    ensure!(
        context.table.is_empty(),
        "runtime resource table is populated"
    );
    ensure_runtime_stacks_empty(context)
}

fn ensure_runtime_stacks_empty(context: &Ctx) -> wasmtime::Result<()> {
    ensure!(
        context.starstream.instance_stack.is_empty(),
        "runtime instance stack is populated"
    );
    ensure!(
        context.starstream.effect_stack.is_empty(),
        "runtime effect stack is populated"
    );
    Ok(())
}

fn is_language_trap(error: &wasmtime::Error) -> bool {
    matches!(
        error.downcast_ref::<Trap>(),
        Some(Trap::UnreachableCodeReached | Trap::IntegerOverflow | Trap::IntegerDivisionByZero)
    )
}
