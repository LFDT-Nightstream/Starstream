//! KINK adapter for the Starstream compiler and Wasmtime runtime.

#[allow(dead_code, clippy::chunks_exact_to_as_chunks)]
#[path = "../../../../starstream-runtime/tests/common/mod.rs"]
mod common;
#[path = "starstream-native-oracle/utxo_replay.rs"]
mod utxo_replay;
#[path = "starstream-native-oracle/wit.rs"]
mod wit;

use wit::{observed_resource_script_signatures, observed_type_schemas};

use std::cell::RefCell;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::io;
use std::path::Path;
use std::sync::{Arc, Mutex};

use common::{Ctx, ENGINE, UtxoCtx};
use miette::Diagnostic as _;
use serde_json::{Value, json};
use sha2::{Digest as _, Sha256};
use starstream_compiler::typecheck::{TypeError, TypeErrorKind};
use starstream_compiler::{ModuleGraph, parse_program, typecheck_modules, typecheck_program};
use starstream_runtime::{
    Contract, ContractInstance, ContractLookup, Utxo, UtxoExport, UtxoMainExport,
};
use starstream_to_wasm::{CompileResult, to_kebab_case};
use starstream_types::{FileSystem, IntWidth, MemoryFs, Type as StarType, UnaryOp, encode_digest};
use wasmtime::component::{Component, Val, types::Type};
use wasmtime::error::Context as _;
use wasmtime::{Store, Trap, bail, ensure, format_err};

struct InvocationArguments<'a> {
    values: &'a [Value],
    borrowed_utxo_source: Option<&'a str>,
    check_overflows: bool,
    expect_empty_runtime: bool,
    inspect_utxo_state: bool,
    replay_utxo_methods: &'a [Value],
}

#[tokio::main(flavor = "current_thread")]
async fn main() -> Result<(), Box<dyn std::error::Error>> {
    let request: Value = serde_json::from_reader(io::stdin().lock())?;
    if request["protocol"] != "kink-implementation/6" {
        return Err("unsupported KINK implementation protocol".into());
    }
    let source = request["inputs"]["pgm"]["$text"]
        .as_str()
        .ok_or("expected Starstream source text in inputs.pgm")?;
    let arguments = request["inputs"]
        .get("arguments")
        .map(|arguments| {
            arguments
                .as_array()
                .ok_or("expected an array in inputs.arguments")
        })
        .transpose()?
        .map_or(&[][..], Vec::as_slice);
    let constructor = request["inputs"]["constructor_entry"]
        .as_str()
        .filter(|name| *name != "$no_constructor");
    let script = request["inputs"]["script_entry"]
        .as_str()
        .filter(|name| *name != "$default_script");
    let method = request["inputs"]["method_entry"]
        .as_str()
        .filter(|name| *name != "$no_method");
    let dependency = request["inputs"]["dependency_path"]
        .as_str()
        .filter(|path| !path.is_empty())
        .map(|path| {
            let encoded = request["inputs"]["dependency_source"]["$hex"]
                .as_str()
                .ok_or("expected imported file bytes in inputs.dependency_source")?;
            Ok::<_, Box<dyn std::error::Error>>((path, hex::decode(encoded)?))
        })
        .transpose()?;
    let dependency = dependency
        .as_ref()
        .map(|(path, source)| (*path, source.as_slice()));
    let inspect_module = request["inputs"]["inspect_module"]
        .as_bool()
        .unwrap_or(false);
    let borrowed_utxo_source = request["inputs"]["borrowed_utxo_source"]["$hex"]
        .as_str()
        .filter(|source| !source.is_empty())
        .map(|source| Ok::<_, Box<dyn std::error::Error>>(String::from_utf8(hex::decode(source)?)?))
        .transpose()?;
    let answer = run(
        source,
        InvocationArguments {
            values: arguments,
            borrowed_utxo_source: borrowed_utxo_source.as_deref(),
            check_overflows: request["inputs"]["check_overflows"]
                .as_bool()
                .unwrap_or(true),
            expect_empty_runtime: request["inputs"]["expect_empty_runtime"]
                .as_bool()
                .unwrap_or(false),
            inspect_utxo_state: request["inputs"]["inspect_utxo_state"]
                .as_bool()
                .unwrap_or(false),
            replay_utxo_methods: request["inputs"]["replay_utxo_methods"]
                .as_array()
                .map_or(&[], Vec::as_slice),
        },
        constructor,
        script,
        method,
        dependency,
        inspect_module,
    )
    .await
    .unwrap_or_else(
        |error| json!({"end": "could-not-apply", "reason": format!("{error:#}"), "readings": []}),
    );
    serde_json::to_writer(io::stdout().lock(), &answer)?;
    Ok(())
}

struct Diagnostic {
    message: String,
    reason: Option<String>,
}

impl From<String> for Diagnostic {
    fn from(message: String) -> Self {
        Self {
            message,
            reason: None,
        }
    }
}

fn rejection(diagnostic: Diagnostic) -> Value {
    let mut answer = json!({"end": "rejected", "message": diagnostic.message, "readings": []});
    if let Some(reason) = diagnostic.reason {
        answer["refused"] = json!({"end": "crate::compile_rejected", "reason": reason});
    }
    answer
}

fn type_rejection<'a>(
    message: String,
    errors: impl IntoIterator<Item = (&'a TypeError, bool)>,
) -> Diagnostic {
    let reason = errors
        .into_iter()
        .map(|(error, is_entry)| describe_type_error(error, is_entry))
        .collect::<Vec<_>>()
        .join("|");
    Diagnostic {
        message,
        reason: Some(reason),
    }
}

fn describe_type_error(error: &TypeError, is_entry: bool) -> String {
    let origin = if is_entry { "entry" } else { "dependency" };
    let class = match &**error {
        TypeErrorKind::UnknownName { .. } if is_entry => "unbound-name",
        TypeErrorKind::ArgumentTypeMismatch {
            expected: StarType::Bool,
            found: StarType::Int(IntWidth::I64),
            position: 1,
        } if is_entry && has_foreign_bool_parameter_note(error) => {
            "argument-1-i64-to-bool:dependency-parameter"
        }
        TypeErrorKind::UnaryMismatch {
            op: UnaryOp::Negate,
            found: StarType::Int(IntWidth::U8 | IntWidth::U16),
        } => "unsigned-negation",
        TypeErrorKind::LiteralOutOfRange {
            ty: StarType::Int(IntWidth::U8 | IntWidth::U16 | IntWidth::I32 | IntWidth::I64),
            ..
        } => "integer-literal-out-of-range",
        TypeErrorKind::AbiMethodNotFound {
            abi_name,
            method_name,
        } => {
            return format!("type:{origin}:abi-method-not-found:{abi_name}.{method_name}");
        }
        TypeErrorKind::ArityMismatch { expected, found } => {
            return format!("type:{origin}:arity-mismatch:{expected}:{found}");
        }
        TypeErrorKind::ReturnMismatch { expected, found } => {
            return format!(
                "type:{origin}:return-mismatch:{}:{}",
                expected.compact_display(),
                found.compact_display()
            );
        }
        _ => return "type:unclassified".into(),
    };
    format!("type:{origin}:{class}")
}

fn dependency_source_locus(
    directory: &Path,
    path: &Path,
    source: &str,
    range: std::ops::Range<usize>,
) -> Option<String> {
    let relative = path.strip_prefix(directory).ok()?.to_str()?;
    let text = source.get(range)?;
    Some(format!(":source=./{relative}:{text}"))
}

fn has_foreign_bool_parameter_note(error: &TypeError) -> bool {
    // Module typechecking relocates a label into a related diagnostic only when
    // the label belongs to a different module.
    error.related().into_iter().flatten().any(|note| {
        note.to_string() == "parameter expects `bool`"
            && note.source_code().is_some_and(|source| {
                note.labels().into_iter().flatten().any(|label| {
                    let Ok(contents) = source.read_span(label.inner(), 0, 0) else {
                        return false;
                    };
                    let Some(start) = label.offset().checked_sub(contents.span().offset()) else {
                        return false;
                    };
                    contents.data().get(start..start + label.len()) == Some(b"bool")
                })
            })
    })
}

fn argument(value: &Value, parameter: &str, ty: Type) -> wasmtime::Result<Val> {
    if let Type::Record(record) = &ty {
        let fields = value["RecordValue"]["fields"]
            .as_object()
            .with_context(|| format!("expected record fields for parameter {parameter}"))?;
        ensure!(
            fields.len() == record.fields().len(),
            "expected {} fields for record parameter {parameter}, got {}",
            record.fields().len(),
            fields.len()
        );
        let values = record
            .fields()
            .map(|field| {
                let value = fields.get(field.name).with_context(|| {
                    format!(
                        "missing field {} in record parameter {parameter}",
                        field.name
                    )
                })?;
                Ok((
                    field.name.to_owned(),
                    argument(value, field.name, field.ty)?,
                ))
            })
            .collect::<wasmtime::Result<Vec<_>>>()?;
        return Ok(Val::Record(values));
    }
    if let Type::Option(option) = &ty {
        let variant = &value["VariantValue"];
        ensure!(
            variant["ty"] == "Option",
            "expected Option for parameter {parameter}"
        );
        return match variant["case"].as_str() {
            Some("Some") => Ok(Val::Option(Some(Box::new(argument(
                &variant["payload"],
                parameter,
                option.ty(),
            )?)))),
            Some("None") if variant["payload"].as_str() == Some("Unit") => Ok(Val::Option(None)),
            _ => bail!("invalid Option argument {value} for parameter {parameter}"),
        };
    }
    if let Type::Result(result) = &ty {
        let variant = &value["VariantValue"];
        ensure!(
            variant["ty"] == "Result",
            "expected Result for parameter {parameter}"
        );
        let payload = &variant["payload"];
        return match variant["case"].as_str() {
            Some("Ok") => Ok(Val::Result(Ok(result_payload(
                payload,
                parameter,
                result.ok(),
            )?))),
            Some("Err") => Ok(Val::Result(Err(result_payload(
                payload,
                parameter,
                result.err(),
            )?))),
            _ => bail!("invalid Result argument {value} for parameter {parameter}"),
        };
    }
    if let Type::Tuple(tuple) = &ty {
        let [left, right] =
            tuple
                .types()
                .collect::<Vec<_>>()
                .try_into()
                .map_err(|types: Vec<Type>| {
                    format_err!(
                        "expected 2 tuple members for parameter {parameter}, got {}",
                        types.len()
                    )
                })?;
        let tuple = &value["TupleValue"];
        return Ok(Val::Tuple(vec![
            argument(&tuple["left"], parameter, left)?,
            argument(&tuple["right"], parameter, right)?,
        ]));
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
        Type::S64 => value.as_i64().map(Val::S64),
        Type::U8 => value
            .as_u64()
            .and_then(|value| u8::try_from(value).ok())
            .map(Val::U8),
        Type::U32 => value
            .as_u64()
            .and_then(|value| u32::try_from(value).ok())
            .map(Val::U32),
        Type::U64 => value
            .as_u64()
            .or_else(|| value["$int"].as_str()?.parse().ok())
            .map(Val::U64),
        Type::U16 => value
            .as_u64()
            .and_then(|value| u16::try_from(value).ok())
            .map(Val::U16),
        _ => None,
    }
    .with_context(|| format!("invalid argument {value} for parameter {parameter} of type {ty:?}"))
}

fn result_payload(
    payload: &Value,
    parameter: &str,
    ty: Option<Type>,
) -> wasmtime::Result<Option<Box<Val>>> {
    if let Some(ty) = ty {
        return Ok(Some(Box::new(argument(payload, parameter, ty)?)));
    }
    ensure!(
        payload.as_str() == Some("Unit"),
        "expected a unit Result payload for parameter {parameter}"
    );
    Ok(None)
}

async fn run(
    source: &str,
    arguments: InvocationArguments<'_>,
    constructor: Option<&str>,
    script: Option<&str>,
    method: Option<&str>,
    dependency: Option<(&str, &[u8])>,
    inspect_module: bool,
) -> wasmtime::Result<Value> {
    let options = starstream_to_wasm::CompileOptions {
        check_overflows: arguments.check_overflows,
        ..Default::default()
    };
    let compiled = match compile(source, dependency, options) {
        Ok(compiled) => compiled,
        Err(diagnostic) => return Ok(rejection(diagnostic)),
    };
    if !compiled.entry.errors.is_empty() {
        return Ok(rejection(format!("{:?}", compiled.entry.errors).into()));
    }
    let binary_wit = compiled
        .entry
        .binary_wit
        .as_deref()
        .context("missing compiler WIT metadata")?;
    let (resolve, world) = wit_parser::decoding::decode_world(binary_wit)
        .map_err(|error| format_err!("failed to decode compiler WIT metadata: {error:#}"))?;
    let schemas = observed_type_schemas(&resolve, world)?;
    let resource_signatures = if inspect_module {
        observed_resource_script_signatures(&resolve, world)?
    } else {
        BTreeMap::new()
    };
    let (component, contract, external_contracts) = link(compiled)?;
    let mut answer = if inspect_module {
        ensure!(
            arguments.values.is_empty()
                && arguments.borrowed_utxo_source.is_none()
                && constructor.is_none()
                && script.is_none()
                && method.is_none(),
            "module inspection does not run entries or accept arguments",
        );
        completed(
            &contract,
            "compiled",
            0,
            serde_json::Map::new(),
            0,
            external_contracts,
            &RuntimeObservations::default(),
        )?
    } else {
        run_linked(
            &component,
            &contract,
            external_contracts,
            arguments,
            constructor,
            script,
            method,
        )
        .await?
    };
    answer["cells"]["record_types"] = json!(schemas.records);
    answer["cells"]["variant_types"] = json!(schemas.variants);
    answer["cells"]["resource_script_signatures"] = json!(resource_signatures);
    Ok(answer)
}

async fn run_linked(
    component: &Component,
    contract: &Contract<Ctx>,
    external_contracts: usize,
    arguments: InvocationArguments<'_>,
    constructor: Option<&str>,
    script: Option<&str>,
    method: Option<&str>,
) -> wasmtime::Result<Value> {
    if let Some(token) =
        constructor.filter(|name| *name == "$load_token" || name.starts_with("token:"))
    {
        ensure!(
            script.is_none(),
            "a direct token operation does not select a script"
        );
        ensure!(
            arguments.borrowed_utxo_source.is_none(),
            "borrowed UTXO input requires a script entry",
        );
        return run_direct_token(
            contract,
            token,
            method,
            arguments.values,
            external_contracts,
        )
        .await;
    }
    if let Some(constructor) = constructor {
        ensure!(
            arguments.borrowed_utxo_source.is_none(),
            "borrowed UTXO input requires a script entry",
        );
        if !arguments.replay_utxo_methods.is_empty() {
            ensure!(
                method.is_none() && script.is_none() && arguments.values.is_empty(),
                "method replay requires a parameterless constructor and its own method list"
            );
            return utxo_replay::run(
                contract,
                constructor,
                arguments.replay_utxo_methods,
                external_contracts,
            )
            .await;
        }
        return run_constructor(
            contract,
            constructor,
            arguments.values,
            method,
            external_contracts,
        )
        .await;
    }
    ensure!(method.is_none(), "method_entry requires constructor_entry");
    let test_id = match script {
        Some("$anonymous_test") => Some("starstream:test:"),
        Some(name) if name.starts_with("starstream:test:") => Some(name),
        _ => None,
    };
    let script = if let Some(test_id) = test_id {
        let ty = component.component_type();
        let mut tests = ty
            .exports(&ENGINE)
            .filter_map(|(name, value)| (value.external_id == Some(test_id)).then_some(name));
        let name = tests
            .next()
            .with_context(|| format!("test {test_id} not found"))?;
        ensure!(tests.next().is_none(), "test {test_id} is ambiguous");
        contract.get_coordination_script(name)?
    } else if let Some(name) = script {
        contract.get_coordination_script(&name.replace('_', "-"))?
    } else {
        let mut scripts = contract.coordination_scripts();
        let Some((_, script)) = scripts.next() else {
            ensure!(
                arguments.values.is_empty() && arguments.borrowed_utxo_source.is_none(),
                "expected no arguments for a declaration-only program"
            );
            return completed(
                contract,
                "compiled",
                0,
                serde_json::Map::new(),
                0,
                external_contracts,
                &RuntimeObservations::default(),
            );
        };
        ensure!(scripts.next().is_none(), "expected one coordination script");
        script?
    };
    let params = script.ty().params();
    let mut store = Store::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    let mut host_prepared_arguments = false;
    let params = if let Some(source) = arguments.borrowed_utxo_source {
        ensure!(
            arguments.values.is_empty()
                && params.len() == 1
                && params
                    .into_iter()
                    .all(|(_, ty)| matches!(ty, Type::Borrow(_))),
            "a borrowed UTXO fixture supplies the only script argument",
        );
        vec![borrowed_utxo_argument(&mut store, source).await?]
    } else {
        ensure!(
            params.len() == arguments.values.len(),
            "expected {} script arguments, got {}",
            params.len(),
            arguments.values.len()
        );
        let mut prepared = Vec::with_capacity(params.len());
        for ((name, ty), value) in params.zip(arguments.values) {
            if let Some(resource) =
                host_resource_argument(&mut store, contract, &instance, value).await?
            {
                prepared.push(resource);
                host_prepared_arguments = true;
            } else {
                prepared.push(argument(value, name, ty)?);
            }
        }
        prepared
    };
    let mut results = vec![Val::Bool(false); script.ty().results().len()];
    let result = instance
        .call_coordination_script(&mut store, &script, params, &mut results)
        .await;
    if arguments.expect_empty_runtime {
        ensure_runtime_cleanup(store.data())?;
    } else if host_prepared_arguments {
        ensure_runtime_stacks_empty(store.data())?;
    }
    let mut observations = RuntimeObservations::capture(store.data())?;
    let output_exports = store.data().output_exports.clone();
    let outputs = store.data().outputs.clone();
    let mut storage = serde_json::Map::new();
    let mut active_methods = 0;
    let (outcome, yield_index) = match (result, results.as_slice(), outputs.as_slice()) {
        (Ok(()), values, outputs) => {
            ensure!(
                outputs.len() == output_exports.len(),
                "missing UTXO export metadata"
            );
            let (lifecycle, index) = match outputs {
                [] => ("unit", 0),
                [utxo] => {
                    let state = utxo_state(&output_exports[0], &mut store, utxo).await?;
                    storage = storage_map(state.storage);
                    active_methods = state.active_methods;
                    if arguments.inspect_utxo_state {
                        observations.utxo_details =
                            inspect_utxo(&output_exports[0], &mut store, utxo).await?;
                        utxo.clone().drop(&mut store).await?;
                    }
                    (state.lifecycle, state.yield_index)
                }
                _ => {
                    for (output, export) in outputs.iter().zip(&output_exports) {
                        let id = store.data_mut().resources.utxo_id(output.context());
                        let state = utxo_state(export, &mut store, output).await?;
                        let mut details = vec![
                            state.lifecycle.to_owned(),
                            format!("yield:{}", state.yield_index),
                            format!("methods:{}", state.active_methods),
                        ];
                        for (position, value) in state.storage.into_iter().enumerate() {
                            details.push(format!("storage:{position}:{value}"));
                        }
                        observations.multi_utxo_outputs.insert(id, details);
                    }
                    ("multiple-utxos", 0)
                }
            };
            let outcome = match values {
                [] if test_id.is_some() => "unit".into(),
                [] => lifecycle.into(),
                [Val::Bool(value)] => value.to_string(),
                [Val::S8(value)] => format!("i8:{value}"),
                [Val::S16(value)] => format!("i16:{value}"),
                [Val::S32(value)] => format!("i32:{value}"),
                [Val::S64(value)] => format!("i64:{value}"),
                [Val::U8(value)] => format!("u8:{value}"),
                [Val::U16(value)] => format!("u16:{value}"),
                [Val::U32(value)] => format!("u32:{value}"),
                [Val::U64(value)] => format!("u64:{value}"),
                _ => bail!("unsupported script result {values:?}"),
            };
            (outcome, index)
        }
        (Err(error), _, [utxo])
            if utxo.context().lock().unwrap().dropped
                && error
                    .chain()
                    .any(|cause| cause.to_string().starts_with("unknown handle index ")) =>
        {
            ("spent-handle".into(), 0)
        }
        (Err(error), _, _)
            if error
                .chain()
                .any(|cause| cause.to_string().starts_with("effect not handled: ")) =>
        {
            ("unhandled-effect".into(), 0)
        }
        (Err(error), _, _) if is_language_trap(&error) => ("trap".into(), 0),
        (Err(error), _, _) => return Err(error),
    };
    completed(
        contract,
        &outcome,
        yield_index,
        storage,
        active_methods,
        external_contracts,
        &observations,
    )
}

async fn host_resource_argument(
    store: &mut Store<Ctx>,
    contract: &Contract<Ctx>,
    instance: &ContractInstance,
    request: &Value,
) -> wasmtime::Result<Option<Val>> {
    if let Some(input) = request.get("HostMintedToken") {
        let ty = input["ty"].as_str().context("expected a token type")?;
        let mint = input["mint"]
            .as_str()
            .context("expected a token mint name")?;
        let export = contract.get_token(&to_kebab_case(ty))?;
        let mint =
            contract.get_token_mint(&export, &format!("[static]token.{}", to_kebab_case(mint)))?;
        let token = instance
            .call_token_mint(&mut *store, &export, &mint, [])
            .await?;
        store.data_mut().resources.record_mint(&token);
        let handle = store.data_mut().table.push(token)?;
        return Ok(Some(Val::Resource(handle.try_into_resource_any(store)?)));
    }
    if let Some(input) = request.get("HostConstructedUtxo") {
        let ty = input["ty"].as_str().context("expected a UTXO type")?;
        let constructor = input["constructor"]
            .as_str()
            .context("expected a UTXO constructor name")?;
        let export = contract.get_utxo(&to_kebab_case(ty))?;
        let constructor = contract.get_utxo_main(
            &export,
            &format!("[static]utxo.{}", to_kebab_case(constructor)),
        )?;
        return Ok(Some(
            construct_utxo_argument(store, instance, &export, &constructor).await?,
        ));
    }
    Ok(None)
}

/// Construct the caller's input directly, before the script runs.
async fn borrowed_utxo_argument(store: &mut Store<Ctx>, source: &str) -> wasmtime::Result<Val> {
    let wasm =
        common::compile_contract(source).context("failed to compile borrowed UTXO fixture")?;
    let component = Component::from_binary(&ENGINE, &wasm)?;
    let contract = Contract::new(&component, None, common::NoopContractLookup)?;
    let instance = contract.instantiate(&mut *store).await?;
    let mut utxos = contract.utxos();
    let (_, export) = utxos.next().context("input fixture has no UTXO export")?;
    ensure!(
        utxos.next().is_none(),
        "input fixture exports multiple UTXOs"
    );
    let export = export?;
    let mut constructors = contract.utxo_mains(&export);
    let (_, constructor) = constructors
        .next()
        .context("input fixture has no UTXO constructor")?;
    ensure!(
        constructors.next().is_none(),
        "input fixture exports multiple UTXO constructors"
    );
    construct_utxo_argument(store, &instance, &export, &constructor?).await
}

async fn construct_utxo_argument(
    store: &mut Store<Ctx>,
    instance: &ContractInstance,
    export: &UtxoExport,
    constructor: &UtxoMainExport,
) -> wasmtime::Result<Val> {
    let context = Arc::new(Mutex::new(UtxoCtx::default()));
    store.data_mut().resources.utxo_id(&context);
    let resource = store.data_mut().table.push(Arc::clone(&context))?;
    let resource = resource.try_into_resource_any(&mut *store)?;
    let utxo = instance
        .call_utxo_main(
            &mut *store,
            export,
            constructor,
            context,
            [Val::Resource(resource)],
        )
        .await?;
    let handle = store.data_mut().table.push(utxo)?;
    Ok(Val::Resource(handle.try_into_resource_any(store)?))
}

struct Compilation {
    entry: CompileResult,
    dependencies: Vec<CompileResult>,
}

#[derive(Default)]
struct ContractLibrary {
    available: HashMap<String, Contract<Ctx>>,
    resolved: RefCell<HashSet<String>>,
}

impl ContractLookup<Ctx> for &ContractLibrary {
    fn get_contract(&self, external_id: &str) -> wasmtime::Result<Contract<Ctx>> {
        let contract = self
            .available
            .get(external_id)
            .with_context(|| format!("linked contract {external_id} was not compiled"))?;
        self.resolved.borrow_mut().insert(external_id.to_owned());
        Ok(contract.clone())
    }
}

fn link(compiled: Compilation) -> wasmtime::Result<(Component, Contract<Ctx>, usize)> {
    let mut library = ContractLibrary::default();
    for dependency in compiled.dependencies {
        let wasm = dependency
            .to_component()
            .map_err(|error| format_err!("failed to build a dependency component: {error:#}"))?;
        let component = Component::from_binary(&ENGINE, &wasm)?;
        let id = encode_digest(&Sha256::digest(&wasm).into());
        let contract = Contract::new(&component, None, &library)?;
        library.available.insert(id, contract);
    }
    library.resolved.get_mut().clear();
    let wasm = compiled
        .entry
        .to_component()
        .map_err(|error| format_err!("failed to build a Wasm component: {error:#}"))?;
    let component = Component::from_binary(&ENGINE, &wasm)?;
    let contract = Contract::new(&component, None, &library)?;
    Ok((component, contract, library.resolved.into_inner().len()))
}

fn compile(
    source: &str,
    dependency: Option<(&str, &[u8])>,
    options: starstream_to_wasm::CompileOptions,
) -> Result<Compilation, Diagnostic> {
    if let Some((path, helper)) = dependency {
        let directory = Path::new("/fixture/entry");
        let entry = directory.join("main.star");
        let mut vfs = MemoryFs::new();
        vfs.insert(&entry, source.as_bytes());
        vfs.insert(directory.join(path), helper);
        let mut fs = FileSystem::with_vfs(vfs);
        let graph = ModuleGraph::from_workspace(&mut fs, Path::new("/fixture"))
            .map_err(|errors| format!("{errors:?}"))?;
        let entry = graph
            .find_by_path(&entry)
            .ok_or_else(|| "entry source was not loaded".to_owned())?;
        let typed = typecheck_modules(&graph, Default::default()).map_err(|failure| {
            let mut diagnostic = type_rejection(
                format!("{:?}", failure.errors),
                failure
                    .errors
                    .iter()
                    .map(|(module, error)| (error, *module == entry)),
            );
            if let [(origin, error)] = failure.errors.as_slice()
                && *origin != entry
                && let Some(reason) = &mut diagnostic.reason
                && reason == "type:dependency:unsigned-negation"
                && let Some(label) = error
                    .labels()
                    .into_iter()
                    .flatten()
                    .find(|label| label.primary())
            {
                let module = graph.module(*origin);
                if let Some(locus) = dependency_source_locus(
                    directory,
                    &module.abs_path,
                    &module.source,
                    label.offset()..label.offset() + label.len(),
                ) {
                    reason.push_str(&locus);
                }
            }
            diagnostic
        })?;
        let mut dependencies = Vec::new();
        for dependency in typed
            .contract_entries()
            .take_while(|module| *module != entry)
        {
            let result = options.clone().compile_contract(&typed, dependency);
            if !result.errors.is_empty() {
                return Err(format!("{:?}", result.errors).into());
            }
            dependencies.push(result);
        }
        let result = options.compile_contract(&typed, entry);
        if result.errors.is_empty() {
            return Ok(Compilation {
                entry: result,
                dependencies,
            });
        }
        let mut reason = String::from("codegen:unclassified");
        if let [error] = result.errors.as_slice()
            && let Some(origin) = error.module
            && origin != entry
            && error.message == "TODO: Component ABI for function with too many params"
        {
            reason = String::from("codegen:dependency:too-many-flat-parameters");
            let module = typed.module(origin);
            if let Some(locus) = dependency_source_locus(
                directory,
                &module.abs_path,
                &module.source,
                error.span.into_range(),
            ) {
                reason.push_str(&locus);
            }
        }
        return Err(Diagnostic {
            message: format!("{:?}", result.errors),
            reason: Some(reason),
        });
    }

    let parsed = parse_program(source);
    if parsed.has_errors() {
        return Err(format!("{:?}", parsed.errors()).into());
    }
    let program = parsed
        .program()
        .ok_or_else(|| "parser produced no program".to_owned())?;
    let typed = typecheck_program(program, Default::default()).map_err(|failure| {
        type_rejection(
            format!("{:?}", failure.errors),
            failure.errors.iter().map(|error| (error, true)),
        )
    })?;
    Ok(Compilation {
        entry: options.compile(&typed.program),
        dependencies: Vec::new(),
    })
}

async fn run_direct_token(
    contract: &Contract<Ctx>,
    selection: &str,
    burn: Option<&str>,
    arguments: &[Value],
    external_contracts: usize,
) -> wasmtime::Result<Value> {
    let mut tokens = contract.tokens();
    let (_, export) = tokens.next().context("expected a token export")?;
    ensure!(tokens.next().is_none(), "expected one token export");
    let export = export?;
    let mut store = Store::new(&ENGINE, Ctx::default());
    let instance = contract.instantiate(&mut store).await?;
    let token = if selection == "$load_token" {
        let [total] = arguments else {
            bail!("expected a saved token storage word");
        };
        let total = argument(total, "total", Type::S64)?;
        let token = instance
            .load_token(
                &mut store,
                &export,
                export.storage(),
                [("total".to_owned(), total)],
            )
            .await?;
        store.data_mut().resources.record_load(&token);
        token
    } else {
        let name = selection
            .strip_prefix("token:")
            .context("expected a token mint")?;
        let name = format!("[static]token.{}", name.replace('_', "-"));
        let mint = contract.get_token_mint(&export, &name)?;
        let params = mint.ty().params();
        ensure!(
            params.len() == arguments.len(),
            "wrong number of token mint arguments"
        );
        let params = params
            .zip(arguments)
            .map(|((name, ty), value)| argument(value, name, ty))
            .collect::<wasmtime::Result<Vec<_>>>()?;
        let token = match instance
            .call_token_mint(&mut store, &export, &mint, params)
            .await
        {
            Ok(token) => token,
            Err(error) if is_language_trap(&error) => {
                return completed(
                    contract,
                    "trap",
                    0,
                    serde_json::Map::new(),
                    0,
                    external_contracts,
                    &RuntimeObservations::capture(store.data())?,
                );
            }
            Err(error) => return Err(error),
        };
        store.data_mut().resources.record_mint(&token);
        token
    };
    let storage = token.storage(export.storage()).call_get(&mut store).await?;
    if burn.is_some() {
        ensure!(
            matches!(storage.as_slice(), [(name, Val::S64(_))] if name == "total"),
            "expected a single signed i64 total storage field"
        );
    }
    let outcome = if let Some(burn) = burn {
        let name = format!("[static]token.{}", burn.replace('_', "-"));
        let burn = contract.get_token_burn(&export, &name)?;
        let identity = token.resource();
        let mut results = [Val::Bool(false)];
        token.call_burn(&mut store, &burn, &mut results).await?;
        store.data_mut().resources.record_burn(identity);
        ensure_runtime_cleanup(store.data())?;
        ensure!(
            store.data().outputs.is_empty(),
            "direct token burn produced UTXOs"
        );
        let [Val::U64(result)] = results else {
            bail!("expected a u64 burn result, got {results:?}");
        };
        format!("u64:{result}")
    } else {
        "minted".into()
    };
    let mut observations = RuntimeObservations::capture(store.data())?;
    for (position, (_, value)) in storage.into_iter().enumerate() {
        let word = match value {
            Val::S32(value) => i64::from(value),
            Val::S64(value) => value,
            _ => bail!("unsupported token storage {value:?}"),
        };
        observations.token_storage.insert(position, word);
    }
    completed(
        contract,
        &outcome,
        0,
        serde_json::Map::new(),
        0,
        external_contracts,
        &observations,
    )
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

async fn run_constructor(
    contract: &Contract<Ctx>,
    name: &str,
    arguments: &[Value],
    method: Option<&str>,
    external_contracts: usize,
) -> wasmtime::Result<Value> {
    let (_, export) = contract.utxos().next().context("expected a UTXO export")?;
    let export = export?;
    let name = format!("[static]utxo.{}", name.replace('_', "-"));
    let constructor = contract.get_utxo_main(&export, &name)?;
    let mut params = constructor.ty().params().skip(1);
    ensure!(
        params.len() == arguments.len(),
        "expected {} constructor arguments, got {}",
        params.len(),
        arguments.len(),
    );
    let mut store = Store::new(&ENGINE, Ctx::default());
    let context = Arc::new(Mutex::new(UtxoCtx::default()));
    let resource = store.data_mut().table.push(Arc::clone(&context))?;
    let resource = resource.try_into_resource_any(&mut store)?;
    let mut values = vec![Val::Resource(resource)];
    for ((name, ty), value) in params.by_ref().zip(arguments) {
        values.push(argument(value, name, ty)?);
    }
    let instance = contract.instantiate(&mut store).await?;
    let result = async {
        let utxo = instance
            .call_utxo_main(&mut store, &export, &constructor, context, values)
            .await?;
        let mut returned = None;
        if let Some(name) = method {
            let digest: [u8; 32] = Sha256::digest(name).into();
            let [a, b, c, d] = digest.as_chunks::<8>().0 else {
                unreachable!("SHA-256 always produces four u64 words");
            };
            let hash = (
                u64::from_le_bytes(*a),
                u64::from_le_bytes(*b),
                u64::from_le_bytes(*c),
                u64::from_le_bytes(*d),
            );
            {
                let context = utxo.context().lock().unwrap();
                ensure!(
                    !context.dropped && context.methods.contains(&hash),
                    "method {name} is not active"
                );
            }
            let export_name = format!("[method]utxo.{}", name.replace('_', "-"));
            let method = contract.get_utxo_method(&export, &export_name)?;
            ensure!(
                method.ty().params().len() == 1,
                "expected a parameterless method",
            );
            let mut results = match method.ty().results().collect::<Vec<_>>().as_slice() {
                [] => Vec::new(),
                [Type::U64] => vec![Val::Bool(false)],
                _ => bail!("expected a unit or u64 method result"),
            };
            utxo.call_method(
                &mut store,
                &method,
                [Val::Resource(utxo.resource())],
                &mut results,
            )
            .await?;
            if let [Val::U64(result)] = results.as_slice() {
                returned = Some(format!("u64:{result}"));
            }
        }
        Ok((utxo, returned))
    }
    .await;
    let observations = RuntimeObservations::capture(store.data())?;
    let (utxo, returned) = match result {
        Ok(utxo) => utxo,
        Err(error) if is_language_trap(&error) => {
            return completed(
                contract,
                "trap",
                0,
                serde_json::Map::new(),
                0,
                external_contracts,
                &observations,
            );
        }
        Err(error) => return Err(error),
    };
    let state = utxo_state(&export, &mut store, &utxo).await?;
    completed(
        contract,
        returned.as_deref().unwrap_or(state.lifecycle),
        state.yield_index,
        storage_map(state.storage),
        state.active_methods,
        external_contracts,
        &observations,
    )
}

#[derive(Default)]
struct RuntimeObservations {
    events: Vec<String>,
    block_height_calls: usize,
    token_operations: Vec<String>,
    token_holders: BTreeMap<usize, usize>,
    token_storage: BTreeMap<usize, i64>,
    multi_utxo_outputs: BTreeMap<usize, Vec<String>>,
    utxo_details: Vec<String>,
}

async fn inspect_utxo(
    export: &UtxoExport,
    store: &mut Store<Ctx>,
    utxo: &Utxo<Arc<Mutex<UtxoCtx>>>,
) -> wasmtime::Result<Vec<String>> {
    let storage = export.storage().context("expected UTXO storage")?;
    let fields = utxo.storage(storage).call_get(store).await?;
    let mut details = Vec::new();
    for (name, value) in fields {
        let value = match value {
            Val::S32(value) => format!("i32:{value}"),
            Val::S64(value) => format!("i64:{value}"),
            _ => bail!("unsupported persisted UTXO field {name}: {value:?}"),
        };
        details.push(format!("{name}:{value}"));
    }
    let context = utxo.context().lock().unwrap();
    details.push(format!("dropped:{}", context.dropped));
    for (a, b, c, d) in &context.methods {
        details.push(format!("method:{a}:{b}:{c}:{d}"));
    }
    Ok(details)
}

impl RuntimeObservations {
    fn capture(context: &Ctx) -> wasmtime::Result<Self> {
        Ok(Self {
            events: observed_events(context)?,
            block_height_calls: context.block_height_calls,
            token_operations: context.resources.token_operations.clone(),
            token_holders: context.resources.token_holders.clone(),
            ..Self::default()
        })
    }
}

fn observed_events(context: &Ctx) -> wasmtime::Result<Vec<String>> {
    context
        .events
        .iter()
        .map(|event| {
            let mut record = format!("{}/{}", event.abi_name, event.name);
            for argument in &event.params {
                let field = match argument {
                    Val::Bool(value) => format!(":bool:{value}"),
                    Val::S32(value) => format!(":i32:{value}"),
                    Val::S64(value) => format!(":i64:{value}"),
                    Val::U8(value) => format!(":u8:{value}"),
                    Val::U32(value) => format!(":u32:{value}"),
                    Val::U64(value) => format!(":u64:{value}"),
                    _ => bail!("unsupported event payload for {record}"),
                };
                record.push_str(&field);
            }
            Ok(record)
        })
        .collect()
}

fn is_language_trap(error: &wasmtime::Error) -> bool {
    matches!(
        error.downcast_ref::<Trap>(),
        Some(Trap::UnreachableCodeReached | Trap::IntegerOverflow | Trap::IntegerDivisionByZero)
    )
}

struct UtxoState {
    lifecycle: &'static str,
    yield_index: i32,
    storage: Vec<i64>,
    active_methods: usize,
}

async fn utxo_state(
    export: &UtxoExport,
    store: &mut Store<Ctx>,
    utxo: &Utxo<Arc<Mutex<UtxoCtx>>>,
) -> wasmtime::Result<UtxoState> {
    let storage = export.storage().context("expected UTXO storage")?;
    let fields = utxo.storage(storage).call_get(store).await?;
    let index = fields.iter().find(|(name, _)| name == "yield");
    let Some((_, Val::S32(index))) = index else {
        bail!("expected the Wasm continuation's yield index");
    };
    let storage = fields
        .iter()
        .filter_map(|(_, value)| match value {
            Val::S64(value) => Some(*value),
            _ => None,
        })
        .collect();
    let context = utxo.context().lock().unwrap();
    if context.dropped {
        Ok(UtxoState {
            lifecycle: "consumed",
            yield_index: 0,
            storage,
            active_methods: 0,
        })
    } else {
        Ok(UtxoState {
            lifecycle: "suspended",
            yield_index: *index,
            storage,
            active_methods: context.methods.len(),
        })
    }
}

fn storage_map(storage: Vec<i64>) -> serde_json::Map<String, Value> {
    storage
        .into_iter()
        .enumerate()
        .map(|(position, value)| (position.to_string(), json!(value)))
        .collect()
}

fn completed(
    contract: &Contract<Ctx>,
    outcome: &str,
    yield_index: i32,
    storage: serde_json::Map<String, Value>,
    active_methods: usize,
    external_contracts: usize,
    observations: &RuntimeObservations,
) -> wasmtime::Result<Value> {
    let mut utxo_exports = 0;
    let mut method_exports = 0;
    for (_, export) in contract.utxos() {
        let export = export?;
        utxo_exports += 1;
        for (_, method) in contract.utxo_methods(&export) {
            method?;
            method_exports += 1;
        }
    }
    let mut token_exports = 0;
    let mut token_mint_exports = 0;
    let mut token_burn_exports = 0;
    for (_, export) in contract.tokens() {
        let export = export?;
        token_exports += 1;
        for (_, mint) in contract.token_mints(&export) {
            mint?;
            token_mint_exports += 1;
        }
        for (_, burn) in contract.token_burns(&export) {
            burn?;
            token_burn_exports += 1;
        }
    }
    Ok(json!({
        "end": "final",
        "cells": {
            "outcome": outcome,
            "yield_index": yield_index,
            "storage": storage,
            "active_methods": active_methods,
            "script_exports": contract.coordination_script_names().count(),
            "external_contracts": external_contracts,
            "utxo_exports": utxo_exports,
            "utxo_method_exports": method_exports,
            "events": observations.events,
            "block_height_calls": observations.block_height_calls,
            "token_exports": token_exports,
            "token_mint_exports": token_mint_exports,
            "token_burn_exports": token_burn_exports,
            "token_operations": observations.token_operations,
            "token_holders": observations.token_holders,
            "token_storage": observations.token_storage,
            "multi_utxo_outputs": observations.multi_utxo_outputs,
            "utxo_details": observations.utxo_details,
            "diagnostic": "",
        },
        "readings": [],
    }))
}
