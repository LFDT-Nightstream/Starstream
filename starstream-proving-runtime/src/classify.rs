use core::convert::Infallible;

use std::collections::{BTreeSet, HashSet};

use sha2::{Digest as _, Sha256};
use starstream_interleaving_spec::{
    ConstructorIdentity, EffectIdentity, METHOD_WORDS, MethodSelector, StorageKind,
};
use wasm_encoder::Module;
use wasm_encoder::reencode::{self, Reencode};
use wasmparser::{CompositeInnerType, CustomSectionReader, Parser, Payload, TypeRef, ValType};

use crate::coordinator_abi::{
    CoordinatorAbis, SCRIPT_INTERFACE, TYPED_UTXO_INTERFACE_PREFIX, hash_constructor,
};

const UTXO_CONTEXT_INTERFACE: &str = "starstream:std/utxo-context";
const RESUME_METHOD: &str = "[method]utxo-context.resume";
const IMPLEMENTS_METHOD: &str = "[method]utxo-context.implements-method";
const DYNAMIC_UTXO_INTERFACE: &str = "starstream:contract/dynamic-utxo";
const SELF_INTERFACE_PREFIX: &str = "starstream:self/";
pub(crate) const EFFECT_INTERFACE_PREFIX: &str = "starstream:effects/";
pub(crate) const EFFECT_HANDLER_INTERFACE_PREFIX: &str = "starstream:effect-handler/";
pub(crate) const CONSTRUCTOR_PREFIX: &str = "[static]utxo.";
const METHOD_PREFIX: &str = "[method]utxo.";
const GET_STORAGE_EXPORT: &str = "get-storage";
pub(crate) const SET_STORAGE_EXPORT: &str = "set-storage";
const BUILTIN_INTERFACE: &str = "starstream:std/builtin";
const PUSH_EFFECT_HANDLER_FRAME: &str = "push-effect-handler-frame";
const ADD_EFFECT_HANDLER: &str = "add-effect-handler";
const POP_EFFECT_HANDLER_FRAME: &str = "pop-effect-handler-frame";

#[derive(Clone, Debug)]
pub(crate) struct FunctionImport {
    #[cfg(feature = "prover")]
    pub fref: u32,
    pub module: String,
    pub field: String,
    pub params: Box<[ValType]>,
    #[cfg(feature = "prover")]
    pub results: Box<[ValType]>,
}

#[derive(Clone, Debug)]
pub(crate) struct FunctionExport {
    #[cfg(feature = "prover")]
    pub index: u32,
    pub name: String,
    pub params: Box<[ValType]>,
    #[cfg(feature = "prover")]
    pub results: Box<[ValType]>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ExportKind {
    /// `<utxo>#[static]utxo.<name>`: the exported constructor takes the
    /// callee-local `utxo-context` handle before the user arguments. Entered
    /// under the constructor identity its caller commits to.
    Constructor(ConstructorIdentity),
    Mint(ConstructorIdentity, u32),
    /// `<utxo>#[method]utxo.<name>`: the exported method takes the
    /// callee-local resource receiver before the user arguments.
    Method(MethodSelector),
    EnterAttach(u32),
    /// An allowlisted plain export: the transaction entrypoint.
    CoordinationScript,
    /// `<resource>#get-storage`: publishes the storage record when it returns.
    GetStorage(StorageKind),
    /// `<resource>#set-storage`: loads the storage record when it is entered.
    SetStorage(StorageKind),
    /// A compiler-generated export with no interleaving semantics.
    Internal,
    /// `starstream:effect-handler/<abi>#<effect>`: the dispatcher takes the
    /// selected scope's frame id before the effect arguments.
    EffectHandler(EffectIdentity),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ImportKind {
    HasMethod,
    Upcast,
    AssertSignedBy,
    YieldBegin,
    RegisterMethod,
    NewUtxo(ConstructorIdentity),
    Mint(ConstructorIdentity),
    CallMethod(MethodSelector),
    Advice,
    Effect(EffectIdentity),
    PushEffectHandlerFrame,
    AddEffectHandler,
    PopEffectHandlerFrame,
    /// `starstream:contract/scripts#<name>`: a coordination-script call.
    Script,
}

/// Check that the proof system supports the component or core module `wasm`, whose
/// coordination-script exports must be allowlisted, as template building does first.
///
/// This covers the coordinator and effect ABIs and the classification of the core function
/// imports and exports. Template building can still reject their signatures or the core Wasm
/// program itself.
pub fn check_component(
    wasm: &[u8],
    coordination_exports: &[&str],
    contract_digest: &[u8; 32],
) -> Result<(), TemplateBuildError> {
    let coordinator_abis = CoordinatorAbis::decode(wasm, coordination_exports, contract_digest)?;
    let module = first_core_module(wasm)?;
    let types = parse_function_types(module)?;
    classify_exports(module, &types, coordination_exports, &coordinator_abis)?;
    classify_imports(module, &types, &coordinator_abis)?;
    Ok(())
}

/// Classify the function exports of the core `module`, returning them with the kind of each.
pub(crate) fn classify_exports(
    module: &[u8],
    types: &[FunctionSignature],
    coordination_exports: &[&str],
    coordinator_abis: &CoordinatorAbis,
) -> Result<(Vec<FunctionExport>, Vec<ExportKind>), TemplateBuildError> {
    let exports = parse_function_exports(module, types)?;
    let coordination_exports = coordination_exports
        .iter()
        .copied()
        .collect::<BTreeSet<_>>();
    let mut matched_coordination_exports = BTreeSet::new();
    let mut export_kinds = Vec::with_capacity(exports.len());
    for export in &exports {
        let kind = classify_export(export, &coordination_exports, coordinator_abis)?;
        if matches!(kind, ExportKind::CoordinationScript) {
            matched_coordination_exports.insert(export.name.as_str());
        }
        export_kinds.push(kind);
    }
    if let Some(&name) = coordination_exports
        .difference(&matched_coordination_exports)
        .next()
    {
        return Err(TemplateBuildError::MissingCoordinationExport {
            name: name.to_owned(),
        });
    }
    Ok((exports, export_kinds))
}

/// Classify the function imports of the core `module`, rejecting those it uses that the proof
/// system does not model.
pub(crate) fn classify_imports(
    module: &[u8],
    types: &[FunctionSignature],
    coordinator_abis: &CoordinatorAbis,
) -> Result<Vec<(FunctionImport, ImportKind)>, TemplateBuildError> {
    let referenced = referenced_functions(module)?;
    let mut imports = Vec::default();
    for (index, import) in (0..).zip(parse_function_imports(module, types)?) {
        let kind = match classify_import(&import, coordinator_abis) {
            Err(TemplateBuildError::UnsupportedImport { .. }) if !referenced.contains(&index) => {
                ImportKind::Advice
            }
            kind => kind?,
        };
        imports.push((import, kind));
    }
    Ok(imports)
}

/// Indices of the functions that the core `module` calls, exports or takes a reference to.
fn referenced_functions(module: &[u8]) -> Result<HashSet<u32>, TemplateBuildError> {
    struct References(HashSet<u32>);

    impl Reencode for References {
        type Error = Infallible;

        fn function_index(&mut self, index: u32) -> Result<u32, reencode::Error> {
            self.0.insert(index);
            Ok(index)
        }

        fn parse_custom_section(
            &mut self,
            _: &mut Module,
            _: CustomSectionReader<'_>,
        ) -> Result<(), reencode::Error> {
            Ok(())
        }
    }

    let mut references = References(HashSet::default());
    references.parse_core_module(&mut Module::default(), Parser::new(0), module)?;
    Ok(references.0)
}

/// SHA-256 method identity as eight little-endian `u32` limbs.
/// WIT's kebab-case names are converted back to snake_case before hashing.
///
/// TODO: this needs to use the full ABI
/// TODO: and probably we want to share this logic with the compiler somehow
///
// A codegen mismatch causes registered-method lookup to fail.
pub fn method_hash_from_name(name: &str) -> MethodSelector {
    let digest = Sha256::digest(name.replace('-', "_").as_bytes());
    let mut words = [0; METHOD_WORDS];
    for (word, bytes) in words.iter_mut().zip(digest.as_chunks::<4>().0) {
        *word = u32::from_le_bytes(*bytes);
    }
    MethodSelector(words)
}

pub(crate) fn classify_export(
    export: &FunctionExport,
    coordination_exports: &BTreeSet<&str>,
    abis: &CoordinatorAbis,
) -> Result<ExportKind, TemplateBuildError> {
    if let Some((instance, item)) = export.name.split_once('#') {
        if instance.is_empty() {
            return Err(TemplateBuildError::UnclassifiedFunctionExport {
                name: export.name.clone(),
            });
        }
        if let Some(abi) = instance.strip_prefix(EFFECT_HANDLER_INTERFACE_PREFIX) {
            if abis.unsupported_effects.contains(&export.name) {
                return Err(TemplateBuildError::EffectAbi {
                    message: format!(
                        "handler {} takes or returns a handle or passes values through memory, which proving templates do not support",
                        export.name
                    ),
                });
            }
            return Ok(ExportKind::EffectHandler(effect_hash_from_names(abi, item)));
        }
        if let Some(constructor) = item.strip_prefix(CONSTRUCTOR_PREFIX) {
            return Ok(ExportKind::Constructor(hash_constructor(
                &abis.contract_digest,
                instance,
                constructor,
                export.params.get(1..).unwrap_or_default(),
                abis.constructor_signature(&abis.constructor_exports, instance, item)?,
            )?));
        }
        if let Some(method) = item.strip_prefix(METHOD_PREFIX) {
            return Ok(ExportKind::Method(method_hash_from_segment(method)?));
        }
        let storage_kind = if let Some(index) = abis
            .token_interfaces
            .iter()
            .position(|name| name == instance)
        {
            let token_type_id = u32::try_from(index).expect("token type ID fits u32");
            if let Some(name) = item.strip_prefix("[static]token.") {
                let Some(signature) = abis
                    .constructor_exports
                    .get(instance)
                    .and_then(|s| s.get(item))
                else {
                    return Err(TemplateBuildError::UnsupportedTokenBurn {
                        name: export.name.clone(),
                    });
                };
                return Ok(ExportKind::Mint(
                    hash_constructor(
                        &abis.contract_digest,
                        instance,
                        name,
                        &export.params,
                        Some(*signature),
                    )?,
                    token_type_id,
                ));
            }
            if item == "[method]token.attach" {
                return Ok(ExportKind::EnterAttach(token_type_id));
            }
            if let Some(method) = item.strip_prefix("[method]token.") {
                return Ok(ExportKind::Method(method_hash_from_segment(method)?));
            }
            StorageKind::Token { token_type_id }
        } else {
            StorageKind::Utxo
        };
        return Ok(match item {
            GET_STORAGE_EXPORT => ExportKind::GetStorage(storage_kind),
            SET_STORAGE_EXPORT => ExportKind::SetStorage(storage_kind),
            _ => ExportKind::Internal,
        });
    }
    if coordination_exports.contains(export.name.as_str()) {
        return Ok(ExportKind::CoordinationScript);
    }
    Err(TemplateBuildError::UnclassifiedFunctionExport {
        name: export.name.clone(),
    })
}

fn classify_import(
    import: &FunctionImport,
    abis: &CoordinatorAbis,
) -> Result<ImportKind, TemplateBuildError> {
    if import.module == SCRIPT_INTERFACE {
        if !abis.imports.contains_key(&import.field) {
            return Err(TemplateBuildError::CoordinatorAbi {
                message: format!(
                    "script import {} has no component ABI metadata",
                    import.field
                ),
            });
        }
        return Ok(ImportKind::Script);
    }
    if import.module == "starstream:std/ledger" && import.field == "assert-transaction-signed-by" {
        return Ok(ImportKind::AssertSignedBy);
    }
    if import.module == BUILTIN_INTERFACE && import.field == "[method]utxo.has-method" {
        return Ok(ImportKind::HasMethod);
    }
    if import.field == "upcast"
        && [
            SELF_INTERFACE_PREFIX,
            TYPED_UTXO_INTERFACE_PREFIX,
            "starstream:token/",
        ]
        .iter()
        .any(|prefix| import.module.starts_with(prefix))
    {
        return Ok(ImportKind::Upcast);
    }
    if import.module == UTXO_CONTEXT_INTERFACE {
        return Ok(match import.field.as_str() {
            RESUME_METHOD => ImportKind::YieldBegin,
            IMPLEMENTS_METHOD => ImportKind::RegisterMethod,
            // TODO: bind the `coroutine-id-self-*` getters to the coroutine in the proof statement.
            _ => ImportKind::Advice,
        });
    }
    let own = import.module.strip_prefix(SELF_INTERFACE_PREFIX);
    let typed = import
        .module
        .strip_prefix(TYPED_UTXO_INTERFACE_PREFIX)
        .or_else(|| import.module.strip_prefix("starstream:token/"));
    if let Some(resource) = own.or(typed) {
        let mint = import.field.strip_prefix("[static]token.");
        if mint.is_some()
            && !abis
                .constructor_imports
                .get(&import.module)
                .is_some_and(|s| s.contains_key(&import.field))
        {
            return Err(TemplateBuildError::UnsupportedTokenBurn {
                name: format!("{}#{}", import.module, import.field),
            });
        }
        if let Some(constructor) = mint.or_else(|| import.field.strip_prefix(CONSTRUCTOR_PREFIX)) {
            // The identity names the contract that exports the resource: this one,
            // or the one a typed import's `external-id` points to.
            let contract_digest = if own.is_some() {
                &abis.contract_digest
            } else {
                abis.resource_contracts.get(&import.module).ok_or_else(|| {
                    TemplateBuildError::CoordinatorAbi {
                        message: format!("typed resource import {resource} has no external-id"),
                    }
                })?
            };
            let identity = hash_constructor(
                contract_digest,
                resource,
                constructor,
                &import.params,
                abis.constructor_signature(
                    &abis.constructor_imports,
                    &import.module,
                    &import.field,
                )?,
            )?;
            return Ok(if mint.is_some() {
                ImportKind::Mint(identity)
            } else {
                ImportKind::NewUtxo(identity)
            });
        }
        if let Some(method) = import.field.strip_prefix(METHOD_PREFIX) {
            return Ok(ImportKind::CallMethod(method_hash_from_segment(method)?));
        }
        return resource_intrinsic(import);
    }
    if import.module == DYNAMIC_UTXO_INTERFACE {
        return Ok(ImportKind::CallMethod(method_hash_from_segment(
            &import.field,
        )?));
    }
    if import.module == BUILTIN_INTERFACE {
        return match import.field.as_str() {
            PUSH_EFFECT_HANDLER_FRAME => Ok(ImportKind::PushEffectHandlerFrame),
            ADD_EFFECT_HANDLER => Ok(ImportKind::AddEffectHandler),
            POP_EFFECT_HANDLER_FRAME => Ok(ImportKind::PopEffectHandlerFrame),
            _ => resource_intrinsic(import),
        };
    }
    if let Some(abi) = import.module.strip_prefix(EFFECT_INTERFACE_PREFIX) {
        let name = format!("{}#{}", import.module, import.field);
        if abis.unsupported_effects.contains(&name) {
            return Err(TemplateBuildError::EffectAbi {
                message: format!(
                    "effect {name} returns a handle or its result through memory, which proving templates do not support"
                ),
            });
        }
        // TODO: method_hash_from_name already says that this is missing the
        // full abi (the type signature)
        //
        // plus still unsure if just the name of the abi is enough here or not
        return Ok(ImportKind::Effect(effect_hash_from_names(
            abi,
            &import.field,
        )));
    }
    Ok(ImportKind::Advice)
}

/// Classify an import of a resource interface that is no modelled operation: only the canonical
/// ABI's own `[resource-*]` functions are supported.
fn resource_intrinsic(import: &FunctionImport) -> Result<ImportKind, TemplateBuildError> {
    if import.field.starts_with("[resource-") {
        return Ok(ImportKind::Advice);
    }
    Err(TemplateBuildError::UnsupportedImport {
        name: format!("{}#{}", import.module, import.field),
    })
}

/// SHA-256 identity shared by an effect import and its generated handler export.
pub fn effect_hash_from_names(abi: &str, effect: &str) -> EffectIdentity {
    // Effect registrations are SHA-256 of the exact WIT names in the runtime
    // and compiler. Method-name normalization does not apply here.
    let digest = Sha256::digest(format!("{abi}#{effect}"));
    EffectIdentity(std::array::from_fn(|i| {
        u32::from_le_bytes(digest[i * 4..i * 4 + 4].try_into().unwrap())
    }))
}

fn method_hash_from_segment(method: &str) -> Result<MethodSelector, TemplateBuildError> {
    if method.is_empty() {
        return Err(TemplateBuildError::InvalidMethodName(method.to_owned()));
    }
    Ok(method_hash_from_name(method))
}

pub(crate) fn first_core_module(wasm: &[u8]) -> Result<&[u8], TemplateBuildError> {
    if Parser::is_core_wasm(wasm) {
        return Ok(wasm);
    }

    for payload in Parser::new(0).parse_all(wasm) {
        if let Payload::ModuleSection {
            unchecked_range, ..
        } = payload?
        {
            let (Ok(start), Ok(end)) = (
                usize::try_from(unchecked_range.start),
                usize::try_from(unchecked_range.end),
            ) else {
                return Err(TemplateBuildError::InvalidCoreModuleRange(unchecked_range));
            };
            return wasm
                .get(start..end)
                .ok_or(TemplateBuildError::InvalidCoreModuleRange(unchecked_range));
        }
    }
    Err(TemplateBuildError::MissingCoreModule)
}

/// Flattened core parameter and result types of one function type.
type FunctionSignature = (Box<[ValType]>, Box<[ValType]>);

pub(crate) fn parse_function_types(
    module: &[u8],
) -> Result<Vec<FunctionSignature>, TemplateBuildError> {
    let mut types = Vec::new();
    for payload in Parser::new(0).parse_all(module) {
        if let Payload::TypeSection(reader) = payload? {
            for rec_group in reader {
                for subtype in rec_group?.into_types() {
                    let type_index = types.len();
                    let CompositeInnerType::Func(function) = &subtype.composite_type.inner else {
                        return Err(TemplateBuildError::UnsupportedCoreType(type_index));
                    };
                    types.push((function.params().into(), function.results().into()));
                }
            }
        }
    }
    Ok(types)
}

fn parse_function_imports(
    module: &[u8],
    types: &[FunctionSignature],
) -> Result<Vec<FunctionImport>, TemplateBuildError> {
    let mut imports = Vec::new();

    for payload in Parser::new(0).parse_all(module) {
        if let Payload::ImportSection(reader) = payload? {
            for import in reader.into_imports() {
                let import = import?;
                let TypeRef::Func(type_index) = import.ty else {
                    continue;
                };
                let Some(signature) = types.get(type_index as usize) else {
                    return Err(TemplateBuildError::MissingFunctionType {
                        module: import.module.to_owned(),
                        field: import.name.to_owned(),
                        type_index,
                    });
                };
                imports.push(FunctionImport {
                    #[cfg(feature = "prover")]
                    fref: u32::try_from(imports.len() + 1).map_err(|_| {
                        TemplateBuildError::FunctionArityOverflow {
                            module: import.module.to_owned(),
                            field: import.name.to_owned(),
                        }
                    })?,
                    module: import.module.to_owned(),
                    field: import.name.to_owned(),
                    params: signature.0.clone(),
                    #[cfg(feature = "prover")]
                    results: signature.1.clone(),
                });
            }
        }
    }

    Ok(imports)
}

pub(crate) fn parse_function_exports(
    module: &[u8],
    types: &[FunctionSignature],
) -> Result<Vec<FunctionExport>, TemplateBuildError> {
    let mut function_types = Vec::<u32>::new();
    let mut imported_function_count = 0_usize;
    let mut raw_exports = Vec::<(u32, String)>::new();
    let mut code_body_count = 0_usize;
    for payload in Parser::new(0).parse_all(module) {
        match payload? {
            Payload::ImportSection(reader) => {
                for import in reader.into_imports() {
                    let import = import?;
                    if let TypeRef::Func(type_index) = import.ty {
                        function_types.push(type_index);
                        imported_function_count += 1;
                    }
                }
            }
            Payload::FunctionSection(reader) => {
                for type_index in reader {
                    function_types.push(type_index?);
                }
            }
            Payload::ExportSection(reader) => {
                for export in reader {
                    let export = export?;
                    if export.kind != wasmparser::ExternalKind::Func {
                        continue;
                    }
                    raw_exports.push((export.index, export.name.to_owned()));
                }
            }
            Payload::CodeSectionEntry(_) => code_body_count += 1,
            _ => {}
        }
    }

    raw_exports
        .into_iter()
        .map(|(index, name)| {
            let Some(&type_index) = function_types.get(index as usize) else {
                return Err(TemplateBuildError::MissingExportFunction { name, index });
            };
            let Some(signature) = types.get(type_index as usize) else {
                return Err(TemplateBuildError::MissingExportFunctionType { name, type_index });
            };
            if let Some(defined_index) = (index as usize).checked_sub(imported_function_count)
                && defined_index >= code_body_count
            {
                return Err(TemplateBuildError::MissingExportBody { name });
            }
            Ok(FunctionExport {
                #[cfg(feature = "prover")]
                index,
                name,
                params: signature.0.clone(),
                #[cfg(feature = "prover")]
                results: signature.1.clone(),
            })
        })
        .collect()
}

#[derive(Debug, thiserror::Error)]
#[non_exhaustive]
pub enum TemplateBuildError {
    #[error("coordinator ABI: {message}")]
    CoordinatorAbi { message: String },
    #[error("effect ABI: {message}")]
    EffectAbi { message: String },
    #[error(
        "effect scope builtin `{field}` has signature {params:?} -> {results:?}, \
         which does not match the runtime's"
    )]
    InvalidEffectScopeImport {
        field: String,
        params: Box<[ValType]>,
        results: Box<[ValType]>,
    },
    #[error("effect handler export `{name}` must take an i32 frame id first")]
    InvalidEffectHandlerFrameId { name: String },
    #[error("failed to parse core Wasm: {0}")]
    Wasm(#[from] wasmparser::BinaryReaderError),

    #[error("failed to find the functions the core module uses: {0}")]
    FunctionReferences(#[from] reencode::Error),

    #[error("component contains no embedded core module")]
    MissingCoreModule,

    #[error("embedded core module range {0:?} is outside the component")]
    InvalidCoreModuleRange(std::ops::Range<u64>),

    #[error("core type {0} is not a function type")]
    UnsupportedCoreType(usize),

    #[error("function import `{module}`.`{field}` references missing type {type_index}")]
    MissingFunctionType {
        module: String,
        field: String,
        type_index: u32,
    },

    #[error("function import `{module}`.`{field}` has too many parameters or results")]
    FunctionArityOverflow { module: String, field: String },

    #[error("import `{module}`.`{field}` has {count} results; at most one is supported")]
    UnsupportedResultCount {
        module: String,
        field: String,
        count: usize,
    },

    #[error("method import `{module}`.`{field}` does not start with an i32 resource handle")]
    InvalidMethodReceiver { module: String, field: String },

    #[error(
        "import `{module}`.`{field}` has unsupported flattened parameter type {ty:?} at index {index}"
    )]
    UnsupportedImportParameter {
        module: String,
        field: String,
        index: usize,
        ty: ValType,
    },

    #[error(
        "import `{module}`.`{field}` has unsupported flat result types {results:?}; \
         only no result or one i32/i64 result is supported"
    )]
    UnsupportedImportResult {
        module: String,
        field: String,
        results: Box<[ValType]>,
    },

    #[error(
        "export `{name}` has unsupported flat result types {results:?}; \
         only no result or one i32/i64 result is supported"
    )]
    UnsupportedExportResult {
        name: String,
        results: Box<[ValType]>,
    },

    #[error("UTXO {kind} export `{name}` does not start with an i32 {receiver}")]
    InvalidUtxoExportReceiver {
        name: String,
        kind: &'static str,
        receiver: &'static str,
    },

    #[error("export `{name}` has unsupported flattened {kind} type {ty:?} at local {index}")]
    UnsupportedExportLocal {
        name: String,
        kind: &'static str,
        index: usize,
        ty: ValType,
    },

    #[error("token burn `{name}` cannot be proven: the proof system does not model burns yet")]
    UnsupportedTokenBurn { name: String },

    #[error("`{name}` cannot be proven: the proof system does not model it yet")]
    UnsupportedImport { name: String },

    #[error("function export `{name}` has too many flattened input limbs")]
    ExportArityOverflow { name: String },

    #[error("defined function export `{name}` has no matching code body")]
    MissingExportBody { name: String },

    #[error("function export `{name}` references missing function index {index}")]
    MissingExportFunction { name: String, index: u32 },

    #[error("function export `{name}` references missing type {type_index}")]
    MissingExportFunctionType { name: String, type_index: u32 },

    #[error("invalid host-event export bindings for `{name}`: {message}")]
    InvalidExportBindings { name: String, message: String },

    #[error("method name `{0}` has no method segment")]
    InvalidMethodName(String),

    #[error(
        "constructor import `{module}`.`{field}` must return exactly one i32 resource handle, \
         found {results:?}"
    )]
    InvalidConstructorResult {
        module: String,
        field: String,
        results: Box<[ValType]>,
    },

    #[error(
        "builtin import `{module}`.`{field}` has unexpected core signature {params:?} -> {results:?}"
    )]
    InvalidBuiltinSignature {
        module: String,
        field: String,
        params: Box<[ValType]>,
        results: Box<[ValType]>,
    },

    #[error(
        "storage export `{name}` has no `{sibling}` sibling export to derive the storage \
         record's flat layout from"
    )]
    MissingStorageSibling { name: String, sibling: String },

    #[error("token attach export `{0}` must take two handles and return unit")]
    InvalidAttachExport(String),

    #[error("storage export `{name}` has an unexpected signature: {message}")]
    InvalidStorageExport { name: String, message: String },

    #[error("invalid host-event import bindings for `{module}`.`{field}`: {message}")]
    InvalidImportBindings {
        module: String,
        field: String,
        message: String,
    },

    #[cfg(feature = "prover")]
    #[error("invalid component host-event bindings: {0}")]
    InvalidHostEventBindings(#[from] pgl_wasm::WasmBuildError),

    #[cfg(feature = "prover")]
    #[error("failed to extract core Wasm program artifacts: {0}")]
    ProgramExtraction(#[from] pgl_wasm::WasmProgramError),

    #[error(
        "plain function export `{name}` is not classified; add a coordination-script allowlist \
         entry or an explicit export mapping"
    )]
    UnclassifiedFunctionExport { name: String },

    #[error(
        "coordination-script export `{name}` was allowlisted, but no matching function export exists"
    )]
    MissingCoordinationExport { name: String },
}
