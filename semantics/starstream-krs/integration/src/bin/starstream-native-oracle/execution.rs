//! Execute the same typed driver actions against a compiled Starstream component.

use std::collections::HashMap;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::path::{Component as PathPart, Path};
use std::sync::{Arc, Mutex};

use super::common::{CardanoFixture, Ctx, ENGINE, NoopContractLookup, UtxoCtx, method_hash};
use serde::Deserialize;
use serde_json::{Value, json};
use starstream_compiler::typecheck::TypeErrorKind;
use starstream_compiler::{ModuleGraph, parse_program, typecheck_modules, typecheck_program};
use starstream_runtime::{Contract, ContractInstance, Utxo, UtxoExport};
use starstream_to_wasm::{CompileOptions, CompileResult, to_kebab_case};
use starstream_types::{FileSystem, MemoryFs, Type as StarType, TypedProgram, UnaryOp};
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
    let actions: Vec<Action> = inputs
        .get("actions")
        .map(|actions| serde_json::from_value(actions.clone()))
        .transpose()?
        .unwrap_or_default();
    let wasm = compiled
        .to_component()
        .map_err(|error| format_err!("failed to build a Wasm component: {error:#}"))?;
    let component = Component::from_binary(&ENGINE, &wasm)?;
    let contract = Contract::new(&component, None, NoopContractLookup)?;
    let mut driver = Driver {
        contract,
        primary_store: Store::new(&ENGINE, Ctx {
            cardano_fixture: cardano_fixture(inputs)?,
            ..Ctx::default()
        }),
        next_identity: 0,
        live: HashMap::new(),
        snapshots: HashMap::new(),
        observations: Vec::new(),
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
