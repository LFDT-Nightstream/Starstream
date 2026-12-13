//! Execute the same typed driver actions against a compiled Starstream component.

use std::collections::HashMap;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::{Arc, Mutex};

use super::common::{
    Ctx, ENGINE, UtxoCtx, cardano_fixture, language_trap_kind, method_hash, scalar_argument,
    scalar_result_reading,
};
use serde::Deserialize;
use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};
use starstream_compiler::{parse_program, typecheck_program};
use starstream_runtime::{
    Contract, ContractInstance, ContractLookup, Utxo, UtxoContext, UtxoExport,
    get_coordination_script_instance_import,
};
use starstream_to_wasm::{CompileOptions, CompileResult, to_kebab_case};
use starstream_types::{TypedProgram, encode_digest};
use wasmtime::component::{Component, Val, types::Type};
use wasmtime::error::Context as _;
use wasmtime::{Store, bail, ensure, format_err};

type NativeUtxo = Utxo<Arc<Mutex<UtxoCtx>>>;

#[derive(Deserialize)]
enum Action {
    CallScript {
        name: String,
        arguments: Vec<Value>,
    },
    RunTest {
        index: usize,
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

fn options(inputs: &Value) -> CompileOptions {
    CompileOptions {
        check_overflows: inputs["check_overflows"].as_bool().unwrap_or(true),
        ..Default::default()
    }
}

async fn run_component(compiled: CompileResult, inputs: &Value) -> wasmtime::Result<Value> {
    let wasm = compiled
        .to_component()
        .map_err(|error| format_err!("failed to build a Wasm component: {error:#}"))?;
    execute_component(&wasm, inputs, &Dependencies::default()).await
}

#[derive(Default)]
struct Dependencies(HashMap<String, Contract<Ctx>>);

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

async fn execute_component(
    wasm: &[u8],
    inputs: &Value,
    dependencies: &Dependencies,
) -> wasmtime::Result<Value> {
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
            let parameters: Vec<_> = import
                .ty
                .params()
                .map(|(name, ty)| format!("{name}:{ty:?}"))
                .collect();
            let results: Vec<_> = import.ty.results().map(|ty| format!("{ty:?}")).collect();
            let bound = dependencies.0.contains_key(import.external_id);
            observations.push(format!(
                "link:{}:({})->({}):{bound}",
                import.name,
                parameters.join(","),
                results.join(",")
            ));
        }
        observations.sort();
    }
    let mut test_exports: Vec<(String, String)> = ty
        .exports(&ENGINE)
        .filter_map(|(name, export)| {
            export
                .external_id
                .and_then(|id| id.strip_prefix("starstream:test:"))
                .map(|description| (name.to_owned(), description.to_owned()))
        })
        .collect();
    test_exports.sort_by_key(|(name, _)| {
        name.strip_prefix("test")
            .and_then(|n| n.parse::<usize>().ok())
            .unwrap_or(usize::MAX)
    });
    let external_id = encode_digest(&Sha256::digest(wasm).into());
    let contract = match Contract::new(&component, &external_id, dependencies) {
        Ok(contract) => contract,
        Err(error) if observe && error.downcast_ref::<MissingDependency>().is_some() => {
            return Ok(json!({
                "end": "final", "cells": { "outcome": "unlinked", "observations": observations }, "readings": [],
            }));
        }
        Err(error) => return Err(error),
    };
    let mut driver = Driver {
        contract,
        primary_store: Store::new(
            &ENGINE,
            Ctx {
                cardano_fixture: cardano_fixture(inputs)?,
                ..Ctx::default()
            },
        ),
        next_identity: 0,
        live: HashMap::new(),
        snapshots: HashMap::new(),
        observations,
        test_exports,
        trap_kind: None,
        allow_retained_outputs: false,
    };
    let outcome = driver.run(actions).await?;
    let mut cells = json!({"outcome": outcome, "observations": driver.observations});
    if inputs["report_primary_utxos"] == true {
        cells["primary_utxos"] = json!(driver.primary_store.data().coroutines);
    }
    if inputs["report_cardano"] == true {
        let fixture = driver
            .primary_store
            .data()
            .cardano_fixture
            .as_ref()
            .context("missing Cardano fixture")?;
        cells["consumed"] = json!(fixture.consumed);
        cells["remaining"] = json!(fixture.replies);
    }
    if inputs["report_scalar_events"].as_bool().unwrap_or(false) {
        let mut events = Vec::new();
        for event in &driver.primary_store.data().events {
            let params = event
                .params
                .iter()
                .map(scalar_result_reading)
                .collect::<Option<Vec<_>>>()
                .context("non-scalar event parameter in scalar observation")?;
            events.push(json!({
                "abi": event.abi_name.as_ref(),
                "name": event.name.as_ref(),
                "params": params,
            }));
        }
        cells["events"] = Value::Array(events);
    }
    if inputs["report_trap_kind"].as_bool().unwrap_or(false)
        && let Some(kind) = driver.trap_kind
    {
        cells["trap_kind"] = json!(kind);
    }
    Ok(json!({
        "end": "final",
        "cells": cells,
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
    trap_kind: Option<&'static str>,
    allow_retained_outputs: bool,
}

struct Live {
    id: usize,
    export: UtxoExport,
    fresh_store: Option<Store<Ctx>>,
    utxo: NativeUtxo,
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
                if let Some(kind) = language_trap_kind(&error) {
                    ensure_runtime_stacks_empty(self.primary_store.data())?;
                    self.trap_kind = Some(kind);
                    return Ok("trap");
                }
                return Err(error);
            }
        }
        let mut released_suspended_in_primary = false;
        for (_, instance) in self.live.drain() {
            let ended = instance.release(&mut self.primary_store).await?;
            if !ended {
                released_suspended_in_primary = true;
            }
        }
        if self.allow_retained_outputs || released_suspended_in_primary {
            ensure_runtime_stacks_empty(self.primary_store.data())?;
        } else {
            ensure_runtime_cleanup(self.primary_store.data())?;
        }
        Ok("completed")
    }

    async fn step(&mut self, action: Action) -> wasmtime::Result<()> {
        match action {
            Action::RunTest { index } => {
                self.allow_retained_outputs = true;
                let (name, description) = self
                    .test_exports
                    .get(index)
                    .with_context(|| format!("missing test export at index {index}"))?
                    .clone();
                let script = self.contract.get_coordination_script(&name)?;
                let store = &mut self.primary_store;
                let instance = self.contract.instantiate(&mut *store).await?;
                instance
                    .call_coordination_script(&mut *store, &script, &[], &mut [])
                    .await?;
                self.observations
                    .push(format!("test:starstream:test:{description}:unit"));
            }
            Action::RunTests => {
                for (name, description) in &self.test_exports {
                    let script = self.contract.get_coordination_script(name)?;
                    let store = &mut self.primary_store;
                    let instance = self.contract.instantiate(&mut *store).await?;
                    instance
                        .call_coordination_script(&mut *store, &script, &[], &mut [])
                        .await?;
                    self.observations
                        .push(format!("test:starstream:test:{description}:unit"));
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
                    fixture.append_observations(&mut self.observations);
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
                let (instance, context) =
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
                let utxo = instance
                    .call_utxo_main(store, &export, &constructor, context, args)
                    .await?;
                self.record_new(handle, export, None, utxo)?;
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
                let (instance, context) = instantiate(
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
                        Val::Record(saved.storage.clone()),
                    )
                    .await?;
                self.record_new(handle, saved.export.clone(), Some(store), utxo)?;
            }
            Action::Release { handle } => {
                let ended = self
                    .live
                    .remove(&handle)
                    .context("unknown handle")?
                    .release(&mut self.primary_store)
                    .await?;
                if !ended {
                    self.allow_retained_outputs = true;
                }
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

    async fn release(self, primary: &mut Store<Ctx>) -> wasmtime::Result<bool> {
        let Self {
            utxo,
            mut fresh_store,
            ..
        } = self;
        let is_fresh_store = fresh_store.is_some();
        let store = fresh_store.as_mut().unwrap_or(primary);
        let ended = utxo.has_ended();
        utxo.drop(&mut *store).await?;
        if is_fresh_store {
            if ended {
                ensure_runtime_cleanup(store.data())?;
            } else {
                ensure_runtime_stacks_empty(store.data())?;
            }
            return Ok(true);
        }
        Ok(ended)
    }
}

async fn instantiate(
    contract: &Contract<Ctx>,
    store: &mut Store<Ctx>,
    context: UtxoCtx,
) -> wasmtime::Result<(ContractInstance, UtxoContext<Arc<Mutex<UtxoCtx>>>)> {
    // Each component instance keeps its UTXO storage and continuation in globals.
    let coroutine = store.data().coroutines;
    store.data_mut().coroutines = coroutine.checked_add(1).context("too many coroutines")?;
    let context = UtxoContext::new([0; 32], coroutine, Arc::new(Mutex::new(context)));
    let instance = contract.instantiate(store).await?;
    Ok((instance, context))
}

pub(super) fn check(inputs: &Value) -> wasmtime::Result<Value> {
    if inputs
        .get("catalog")
        .is_some_and(|catalog| !catalog.is_null())
    {
        return Ok(json!({
            "end": "could-not-apply",
            "reason": "custom host WIT catalog is outside standalone native typecheck",
            "readings": [],
        }));
    }
    let Some(source) = inputs["pgm"]["$text"].as_str() else {
        return Ok(json!({
            "end": "could-not-apply",
            "reason": "pre-parsed JSON AST input is outside standalone native typecheck",
            "readings": [],
        }));
    };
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
        .map_err(|failure| rejection(format!("{:?}", failure.errors)))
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
        Val::Tuple(values) => {
            let members = values
                .iter()
                .map(result_reading)
                .collect::<wasmtime::Result<Vec<_>>>()?;
            format!("tuple:[{}]", members.join(","))
        }
        _ => scalar_result_reading(value)
            .with_context(|| format!("unexpected script result: {value:?}"))?,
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
        let values = value["Record"]["fields"].as_array().with_context(|| {
            format!("invalid record argument {value} for parameter {parameter}")
        })?;
        let fields = record.fields();
        ensure!(
            values.len() == fields.len(),
            "wrong record arity for parameter {parameter}"
        );
        return values
            .iter()
            .zip(fields)
            .map(|(value, field)| {
                Ok((
                    field.name.to_owned(),
                    argument(value, field.name, field.ty)?,
                ))
            })
            .collect::<wasmtime::Result<_>>()
            .map(Val::Record);
    }
    if let Type::Option(option) = &ty {
        let (index, fields) = variant_argument(value, parameter)?;
        return match (index, fields) {
            (0, []) => Ok(Val::Option(None)),
            (1, [inner]) => Ok(Val::Option(Some(Box::new(argument(
                inner,
                parameter,
                option.ty(),
            )?)))),
            _ => bail!("invalid option argument {value} for parameter {parameter}"),
        };
    }
    if let Type::Result(result) = &ty {
        let (index, fields) = variant_argument(value, parameter)?;
        return match index {
            0 => {
                let payload = match (result.ok(), fields) {
                    (None, []) => None,
                    (Some(ok_ty), [inner]) => Some(Box::new(argument(inner, parameter, ok_ty)?)),
                    _ => bail!("invalid result::ok argument {value} for parameter {parameter}"),
                };
                Ok(Val::Result(Ok(payload)))
            }
            1 => {
                let payload = match (result.err(), fields) {
                    (None, []) => None,
                    (Some(err_ty), [inner]) => Some(Box::new(argument(inner, parameter, err_ty)?)),
                    _ => bail!("invalid result::err argument {value} for parameter {parameter}"),
                };
                Ok(Val::Result(Err(payload)))
            }
            _ => bail!("invalid result discriminant {index} for parameter {parameter}"),
        };
    }
    if let Type::Variant(variant) = &ty {
        let (index, fields) = variant_argument(value, parameter)?;
        let case = variant
            .cases()
            .nth(index)
            .with_context(|| format!("invalid variant index {index} for parameter {parameter}"))?;
        let payload = match (case.ty, fields) {
            (None, []) => None,
            (Some(Type::Record(record)), fields) => {
                let record_fields = record.fields();
                ensure!(
                    fields.len() == record_fields.len(),
                    "wrong variant record arity for parameter {parameter}"
                );
                let vals = fields
                    .iter()
                    .zip(record_fields)
                    .map(|(v, f)| Ok((f.name.to_owned(), argument(v, f.name, f.ty)?)))
                    .collect::<wasmtime::Result<Vec<_>>>()?;
                Some(Box::new(Val::Record(vals)))
            }
            (Some(Type::Tuple(tuple)), fields) => {
                let tuple_types = tuple.types();
                ensure!(
                    fields.len() == tuple_types.len(),
                    "wrong variant tuple arity for parameter {parameter}"
                );
                let vals = fields
                    .iter()
                    .zip(tuple_types)
                    .map(|(v, t)| argument(v, parameter, t))
                    .collect::<wasmtime::Result<Vec<_>>>()?;
                Some(Box::new(Val::Tuple(vals)))
            }
            (Some(payload_ty), [inner]) => Some(Box::new(argument(inner, parameter, payload_ty)?)),
            _ => bail!("invalid variant payload {value} for parameter {parameter}"),
        };
        return Ok(Val::Variant(case.name.to_owned(), payload));
    }
    if let Type::Enum(enum_ty) = &ty {
        let (index, fields) = variant_argument(value, parameter)?;
        ensure!(
            fields.is_empty(),
            "enum case cannot have fields for parameter {parameter}"
        );
        let name = enum_ty
            .names()
            .nth(index)
            .with_context(|| format!("invalid enum index {index} for parameter {parameter}"))?;
        return Ok(Val::Enum(name.to_owned()));
    }
    scalar_argument(value, ty.clone()).with_context(|| {
        format!("invalid argument {value} for parameter {parameter} of type {ty:?}")
    })
}

fn variant_argument<'a>(
    value: &'a Value,
    parameter: &str,
) -> wasmtime::Result<(usize, &'a [Value])> {
    let variant = value
        .get("Variant")
        .with_context(|| format!("invalid variant argument {value} for parameter {parameter}"))?;
    let index = variant["index"]
        .as_u64()
        .with_context(|| format!("missing variant index in {value} for parameter {parameter}"))?
        as usize;
    let fields = variant["fields"]
        .as_array()
        .with_context(|| format!("missing variant fields in {value} for parameter {parameter}"))?;
    Ok((index, fields))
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

#[cfg(test)]
mod tests {
    use super::*;

    const EFFECTS: &str = r#"
abi Effects {
    effect Ask(value: i64) -> i64;
    effect Other(value: i64) -> i64;
}

script fn fail() -> i64 {
    let mut answer: i64 = 0;
    try {
        answer = raise Ask(11);
    } with Other(value) {
        value + 1
    }
    answer
}

script fn control() -> i64 {
    let mut answer: i64 = 0;
    try {
        answer = raise Ask(11);
    } with Ask(value) {
        value + 3
    }
    answer
}
"#;

    async fn invoke(
        contract: &Contract<Ctx>,
        store: &mut Store<Ctx>,
        name: &str,
    ) -> wasmtime::Result<Val> {
        let script = contract.get_coordination_script(name)?;
        let instance = contract.instantiate(&mut *store).await?;
        let mut results = [Val::Bool(false)];
        instance
            .call_coordination_script(store, &script, &[], &mut results)
            .await?;
        let [result] = results;
        Ok(result)
    }

    #[tokio::test]
    async fn store_after_cardano_failure() -> wasmtime::Result<()> {
        let source = include_str!("../../../../../cardano-ledger-krs/kink/context.star");
        let wasm = compile(source, CompileOptions::default())
            .unwrap()
            .to_component()
            .map_err(|error| format_err!("{error:#}"))?;
        let component = Component::from_binary(&ENGINE, &wasm)?;
        let id = encode_digest(&Sha256::digest(&wasm).into());
        let contract = Contract::new(&component, &id, &Dependencies::default())?;
        let fixture = cardano_fixture(&json!({"host_replies":[
            {"Result":{"id":0,"value":17}},
            {"Failed":{"id":1,"reason":"slot unavailable"}},
            {"Result":{"id":2,"value":29}}
        ]}))?;
        let mut store = Store::new(
            &ENGINE,
            Ctx {
                cardano_fixture: fixture,
                ..Ctx::default()
            },
        );
        let failure = invoke(&contract, &mut store, "context").await.unwrap_err();
        assert_eq!(
            language_trap_kind(&failure),
            Some("host-failure"),
            "{failure:#}"
        );
        ensure_runtime_cleanup(store.data())?;
        let retry = invoke(&contract, &mut store, "height-value")
            .await
            .unwrap_err();
        assert!(
            matches!(
                retry.downcast_ref::<wasmtime::Trap>(),
                Some(wasmtime::Trap::CannotEnterComponent)
            ),
            "{retry:#}"
        );
        ensure_runtime_cleanup(store.data())?;
        let fixture = store.data_mut().cardano_fixture.take().unwrap();
        assert_eq!(fixture.calls, ["block-height", "current-slot"]);
        assert_eq!(fixture.replies.len(), 1);
        let mut fresh = Store::new(
            &ENGINE,
            Ctx {
                cardano_fixture: Some(fixture),
                ..Ctx::default()
            },
        );
        assert!(matches!(
            invoke(&contract, &mut fresh, "height-value").await?,
            Val::S64(29)
        ));
        ensure_runtime_cleanup(fresh.data())
    }

    #[tokio::test]
    async fn store_after_unhandled_effect() -> wasmtime::Result<()> {
        let wasm = compile(EFFECTS, CompileOptions::default())
            .unwrap()
            .to_component()
            .map_err(|error| format_err!("{error:#}"))?;
        let component = Component::from_binary(&ENGINE, &wasm)?;
        let id = encode_digest(&Sha256::digest(&wasm).into());
        let contract = Contract::new(&component, &id, &Dependencies::default())?;
        let mut store = Store::new(&ENGINE, Ctx::default());
        assert!(matches!(
            invoke(&contract, &mut store, "control").await?,
            Val::S64(14)
        ));
        ensure_runtime_cleanup(store.data())?;
        let error = invoke(&contract, &mut store, "fail").await.unwrap_err();
        assert!(
            format!("{error:#}").contains("effect not handled:"),
            "{error:#}"
        );
        ensure_runtime_cleanup(store.data())?;
        let mut fresh = Store::new(&ENGINE, Ctx::default());
        assert!(matches!(
            invoke(&contract, &mut fresh, "control").await?,
            Val::S64(14)
        ));
        ensure_runtime_cleanup(fresh.data())?;
        // The runtime cleaned both stacks, but the pinned Wasmtime store
        // still refuses entry even through a newly instantiated component.
        let retry = invoke(&contract, &mut store, "control").await.unwrap_err();
        assert!(
            matches!(
                retry.downcast_ref::<wasmtime::Trap>(),
                Some(wasmtime::Trap::CannotEnterComponent)
            ),
            "{retry:#}"
        );
        assert_eq!(language_trap_kind(&retry), None);
        assert_eq!(language_trap_kind(&error), Some("unhandled-effect"));
        ensure_runtime_cleanup(store.data())
    }
}
