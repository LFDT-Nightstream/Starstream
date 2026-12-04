use std::collections::{BTreeMap, BTreeSet};

use crate::coordinator_abi::{
    CoordinatorAbis, SCRIPT_INTERFACE, ScriptAbi, TYPED_UTXO_INTERFACE_PREFIX, hash_constructor,
};
use crate::effect_abi::{EffectAbi, EffectAbis};
use neo_wasm::host_event_bindings::{
    EventBlock, EventSequenceBuilder, EventSources, HostEventBindings, HostEventBindingsBuilder,
    Limb, MemoryBase, SlotBinding, opaque_value_root,
};
use sha2::{Digest as _, Sha256};
use starstream_interleaving_spec::events::EventKind;
use starstream_interleaving_spec::{
    BLOCK_SIZE, ConstructorIdentity, EffectIdentity, METHOD_WORDS, MethodSelector, StarstreamValue,
    StorageKind,
};
use wasmparser::{CompositeInnerType, Parser, Payload, TypeRef, ValType};

const UTXO_CONTEXT_INTERFACE: &str = "starstream:std/utxo-context";
const RESUME_METHOD: &str = "[method]utxo-context.resume";
const IMPLEMENTS_METHOD: &str = "[method]utxo-context.implements-method";
const DYNAMIC_UTXO_INTERFACE: &str = "starstream:contract/dynamic-utxo";
const SELF_INTERFACE_PREFIX: &str = "starstream:self/";
const EFFECT_INTERFACE_PREFIX: &str = "starstream:effects/";
const EFFECT_HANDLER_INTERFACE_PREFIX: &str = "starstream:effect-handler/";
const CONSTRUCTOR_PREFIX: &str = "[static]utxo.";
const METHOD_PREFIX: &str = "[method]utxo.";
const GET_STORAGE_EXPORT: &str = "get-storage";
const SET_STORAGE_EXPORT: &str = "set-storage";
const BUILTIN_INTERFACE: &str = "starstream:std/builtin";
const PUSH_EFFECT_HANDLER_FRAME: &str = "push-effect-handler-frame";
const ADD_EFFECT_HANDLER: &str = "add-effect-handler";
const POP_EFFECT_HANDLER_FRAME: &str = "pop-effect-handler-frame";

/// Schema tag of a flat `i32`/`i64` value tuple committed as an opaque root.
pub const FLAT_VALUE_SCHEMA_TAG: u32 = u32::from_le_bytes(*b"SSFL");

/// Flat tuples of up to this many words are committed inline.
pub const INLINE_ROOT_WORDS: usize = 4;
const ROOT_WORDS: usize = 4;
const _: () = assert!(INLINE_ROOT_WORDS <= ROOT_WORDS);

/// Host-event templates for one compiled component.
#[derive(Clone, Debug)]
pub struct ComponentTemplates {
    pub program_tables: neo_wasm::WasmProgramTables,
    pub bindings: HostEventBindings,
    /// Import frefs keyed by `(module, field)`.
    pub import_frefs: BTreeMap<(String, String), u32>,
    /// Export frefs keyed by name.
    pub export_frefs: BTreeMap<String, u32>,
    /// Resource kind restored by each storage setter, keyed by function reference.
    pub(crate) storage_setters: BTreeMap<u32, StorageKind>,
    /// Exports that can start a coordinator, new UTXO, or loaded input.
    pub(crate) initial_exports: Vec<u32>,
}

impl ComponentTemplates {
    /// The function reference of the `module`.`field` import.
    #[must_use]
    pub fn import_fref(&self, module: &str, field: &str) -> Option<u32> {
        self.import_frefs
            .get(&(module.to_owned(), field.to_owned()))
            .copied()
    }

    /// The function reference of the named export.
    #[must_use]
    pub fn export_fref(&self, name: &str) -> Option<u32> {
        self.export_frefs.get(name).copied()
    }
}

#[derive(Clone, Debug)]
struct FunctionImport {
    fref: u32,
    module: String,
    field: String,
    params: Box<[ValType]>,
    results: Box<[ValType]>,
}

#[derive(Clone, Debug)]
struct FunctionExport {
    index: u32,
    name: String,
    params: Box<[ValType]>,
    results: Box<[ValType]>,
}

struct ExportEvents {
    entry: Vec<EventBlock>,
    exit: Vec<EventBlock>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ExportKind {
    /// `<utxo>#[static]utxo.<name>`: the exported constructor takes the
    /// callee-local `utxo-context` handle before the user arguments. Entered
    /// under the constructor identity its caller commits to.
    Constructor(ConstructorIdentity),
    Mint(ConstructorIdentity, u32),
    /// `<token>#[static]token.<name>` without a mint signature: a `burn fn`
    /// taking the owned token. Unmodeled by the proof, so it gets no template.
    Burn,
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

/// Event builder that reserves whole blocks for roots.
struct Sequence {
    builder: EventSequenceBuilder,
    words: usize,
    root_block: Option<usize>,
}

/// Sources and schema for one four-word value root.
struct Root {
    schema: [u32; 4],
    sources: Vec<SlotBinding>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ImportKind {
    HasMethod,
    Upcast,
    Attach,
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
}

struct ImportEvents {
    call: Vec<EventBlock>,
    return_: Option<Vec<EventBlock>>,
}

/// Build host-event templates from a core Wasm module or component.
/// Coordination-script exports must be allowlisted.
///
/// Every allowlisted script opens with `EnterCall` under its script identity,
/// whether it runs as the transaction's entry or through a script import, so a
/// contract has one binding set regardless of its role. Likewise every
/// constructor opens with `EnterConstructor` under its constructor identity.
/// `contract_digest` is the raw SHA-256 digest supplied by the loader.
/// The caller authenticates this identity; it is included in the program bindings.
pub fn build_component_templates(
    wasm: &[u8],
    coordination_exports: &[&str],
    contract_digest: &[u8; 32],
) -> Result<ComponentTemplates, TemplateBuildError> {
    let coordinator_abis = CoordinatorAbis::decode(wasm, coordination_exports, contract_digest)?;
    build_templates(wasm, coordination_exports, &coordinator_abis)
}

fn build_templates(
    wasm: &[u8],
    coordination_exports: &[&str],
    coordinator_abis: &CoordinatorAbis,
) -> Result<ComponentTemplates, TemplateBuildError> {
    let effect_abis = EffectAbis::decode(wasm)?;
    let module = first_core_module(wasm)?;
    let artifacts = neo_wasm::extract_wasm_program_artifacts(module)?;
    let types = parse_function_types(module)?;
    let imports = parse_function_imports(module, &types)?;
    let exports = parse_function_exports(module, &types)?;
    let coordination_exports = coordination_exports
        .iter()
        .copied()
        .collect::<BTreeSet<_>>();
    let mut matched_coordination_exports = BTreeSet::new();
    let mut bindings = HostEventBindingsBuilder::new(&artifacts.tables);
    let mut import_frefs = BTreeMap::new();
    let mut export_frefs = BTreeMap::new();
    let mut initial_exports = Vec::new();
    let mut storage_setters = BTreeMap::new();

    for export in &exports {
        let fref = export.index.saturating_add(1);
        let classified = classify_export(export, &coordination_exports, coordinator_abis)?;
        if classified == ExportKind::Burn {
            // TODO: model token burns in the interleaving proof
            continue;
        }
        export_frefs.insert(export.name.clone(), fref);
        if matches!(
            classified,
            ExportKind::CoordinationScript
                | ExportKind::Constructor(_)
                | ExportKind::Mint(..)
                | ExportKind::SetStorage(_)
        ) {
            initial_exports.push(fref);
        }
        if let ExportKind::SetStorage(kind) = classified {
            storage_setters.insert(fref, kind);
        }
        if matches!(classified, ExportKind::CoordinationScript) {
            matched_coordination_exports.insert(export.name.as_str());
        }
        let export_events = build_export_events(
            export,
            classified,
            &exports,
            effect_abis.exports.get(&export.name),
            coordinator_abis.exports.get(&export.name),
        )?;
        bindings
            .export(fref, export_events.entry, export_events.exit)
            .map_err(|error| TemplateBuildError::InvalidExportBindings {
                name: export.name.clone(),
                message: error.to_string(),
            })?;
    }
    if let Some(&name) = coordination_exports
        .difference(&matched_coordination_exports)
        .next()
    {
        return Err(TemplateBuildError::MissingCoordinationExport {
            name: name.to_owned(),
        });
    }

    for import in imports {
        import_frefs.insert((import.module.clone(), import.field.clone()), import.fref);
        let events = if import.module == SCRIPT_INTERFACE {
            let script = coordinator_abis.imports.get(&import.field).ok_or_else(|| {
                TemplateBuildError::CoordinatorAbi {
                    message: format!(
                        "script import {} has no component ABI metadata",
                        import.field
                    ),
                }
            })?;
            build_coordinator_template(&import, script)?
        } else {
            build_import_template(&import, coordinator_abis)?
        };
        let binding = match events.return_ {
            Some(return_events) => bindings.split_import(import.fref, events.call, return_events),
            None => bindings.import(import.fref, events.call),
        };
        binding.map_err(|error| TemplateBuildError::InvalidImportBindings {
            module: import.module.clone(),
            field: import.field.clone(),
            message: error.to_string(),
        })?;
    }

    let bindings = bindings.finish()?;

    Ok(ComponentTemplates {
        program_tables: artifacts.tables,
        bindings,
        import_frefs,
        export_frefs,
        initial_exports,
        storage_setters,
    })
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

/// Opaque schema for a flat tuple: tag, length, and `i64` bitmap.
///
/// The bitmap creates a different schema for (u32, u64) and (u32, u32, 32),
/// which are otherwise the same (64bits don't fit on the goldilocks field)
///
/// TODO: in practice we can't extract everything from the lowered signature
/// though, so eventually we'll need to hook-up to compiler/WIT metadata
pub fn value_schema(types: &[ValType]) -> [u32; 4] {
    let wide = types
        .iter()
        .enumerate()
        .filter(|(_, ty)| **ty == ValType::I64)
        .fold(0_u64, |mask, (index, _)| mask | (1 << index.min(63)));
    [
        FLAT_VALUE_SCHEMA_TAG,
        u32::try_from(types.len()).expect("Wasm tuple arity fits u32"),
        wide as u32,
        (wide >> 32) as u32,
    ]
}

/// Native root for a flat `i32`/`i64` tuple, matching template commitment.
/// Tuples of at most four words are zero-padded; wider tuples use the
/// `SSFL` opaque schema.
pub fn flat_value_root(types: &[ValType], values: &[u64]) -> StarstreamValue {
    assert_eq!(types.len(), values.len(), "one value per flat type");
    let mut words = Vec::with_capacity(types.len() * 2);
    for (ty, &value) in types.iter().zip(values) {
        match ty {
            ValType::I32 => {
                assert!(value <= u64::from(u32::MAX), "i32 value fits 32 bits");
                words.push(value);
            }
            ValType::I64 => words.extend([value & 0xffff_ffff, value >> 32]),
            other => panic!("flat values are i32 or i64, not {other:?}"),
        }
    }
    if words.len() <= INLINE_ROOT_WORDS {
        let mut root = [0; ROOT_WORDS];
        root[..words.len()].copy_from_slice(&words);
        return StarstreamValue(root);
    }
    StarstreamValue(
        opaque_value_root(value_schema(types), &words).expect("32-bit limbs are canonical"),
    )
}

impl ExportKind {
    const fn name(self) -> &'static str {
        match self {
            Self::Mint(..) => "mint",
            Self::Burn => "burn",
            Self::Constructor(_) => "constructor",
            Self::EnterAttach(_) => "token attach",
            Self::Method(_) => "method",
            Self::CoordinationScript => "coordination script",
            Self::GetStorage(_) => "get-storage",
            Self::SetStorage(_) => "set-storage",
            Self::Internal => "internal",
            Self::EffectHandler(_) => "effect handler",
        }
    }
}

/// Identity of an exported constructor, resolved using the same ABI as its entry event.
pub fn constructor_identity(
    wasm: &[u8],
    contract_digest: &[u8; 32],
    utxo: &str,
    constructor: &str,
) -> Result<ConstructorIdentity, TemplateBuildError> {
    let module = first_core_module(wasm)?;
    let name = format!("{utxo}#{CONSTRUCTOR_PREFIX}{constructor}");
    let exports = parse_function_exports(module, &parse_function_types(module)?)?;
    let export = exports
        .iter()
        .find(|export| export.name == name)
        .ok_or(TemplateBuildError::UnclassifiedFunctionExport { name })?;
    let abis = CoordinatorAbis::decode(wasm, &[], contract_digest)?;
    let ExportKind::Constructor(identity) = classify_export(export, &BTreeSet::new(), &abis)?
    else {
        return Err(TemplateBuildError::UnclassifiedFunctionExport {
            name: export.name.clone(),
        });
    };
    Ok(identity)
}

fn classify_export(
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
            let interface = u32::try_from(index).expect("component interface index fits u32");
            if let Some(name) = item.strip_prefix("[static]token.")
                && let Some(signature) = abis
                    .constructor_exports
                    .get(instance)
                    .and_then(|s| s.get(item))
            {
                return Ok(ExportKind::Mint(
                    hash_constructor(
                        &abis.contract_digest,
                        instance,
                        name,
                        &export.params,
                        Some(*signature),
                    )?,
                    interface,
                ));
            }
            if item.starts_with("[static]token.") {
                if export.params.first() != Some(&ValType::I32) {
                    return Err(TemplateBuildError::UnclassifiedFunctionExport {
                        name: export.name.clone(),
                    });
                }
                return Ok(ExportKind::Burn);
            }
            if item == "[method]token.attach" {
                return Ok(ExportKind::EnterAttach(interface));
            }
            if let Some(method) = item.strip_prefix("[method]token.") {
                return Ok(ExportKind::Method(method_hash_from_segment(method)?));
            }
            StorageKind::Token { interface }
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

fn flat_limbs(ty: ValType) -> impl ExactSizeIterator<Item = Limb> {
    let count = match ty {
        ValType::I32 => 1,
        ValType::I64 => 2,
        _ => unreachable!("flat values must be i32 or i64"),
    };
    [Limb::Lo, Limb::Hi].into_iter().take(count)
}

impl Root {
    fn unit() -> Self {
        Self::value(&[], Vec::new())
    }

    fn value(types: &[ValType], sources: Vec<SlotBinding>) -> Self {
        Self {
            schema: value_schema(types),
            sources,
        }
    }
}

impl Sequence {
    fn op(discriminant: EventKind) -> Self {
        Self {
            builder: EventSequenceBuilder::op(discriminant.tag()),
            words: 1,
            root_block: None,
        }
    }

    fn map(
        mut self,
        words: usize,
        f: impl FnOnce(EventSequenceBuilder) -> Result<EventSequenceBuilder, neo_wasm::WasmBuildError>,
    ) -> Result<Self, neo_wasm::WasmBuildError> {
        self.builder = f(self.builder)?;
        self.words += words;
        Ok(self)
    }

    fn constant_i32(self, value: u32) -> Result<Self, neo_wasm::WasmBuildError> {
        self.map(1, |builder| builder.constant_i32(value))
    }

    fn arg_i32(self, arg: u8) -> Result<Self, neo_wasm::WasmBuildError> {
        self.map(1, |builder| builder.arg_i32(arg))
    }

    fn arg_i64(self, arg: u8) -> Result<Self, neo_wasm::WasmBuildError> {
        self.map(2, |builder| builder.arg_i64(arg))
    }

    /// Append a root in its own four-word slot.
    fn root(mut self, root: Root) -> Result<Self, neo_wasm::WasmBuildError> {
        let offset = self.words % BLOCK_SIZE;
        if offset + ROOT_WORDS > BLOCK_SIZE || self.root_block == Some(self.words / BLOCK_SIZE) {
            for _ in offset..BLOCK_SIZE {
                self = self.constant_i32(0)?;
            }
        }
        self.root_block = Some(self.words / BLOCK_SIZE);
        let words = root.sources.len();
        if words <= INLINE_ROOT_WORDS {
            for source in root.sources {
                self = self.map(1, |builder| builder.push(source))?;
            }
            for _ in words..ROOT_WORDS {
                self = self.constant_i32(0)?;
            }
            return Ok(self);
        }
        let mut sources = EventSources::new();
        for source in root.sources {
            sources = sources.push(source);
        }
        self.map(ROOT_WORDS, |builder| builder.opaque(root.schema, sources))
    }

    fn call_arguments(
        self,
        params: &[ValType],
        root: Root,
        resources: &[(usize, u8)],
    ) -> Result<Self, neo_wasm::WasmBuildError> {
        let mut sources = root.sources.into_iter();
        let mut values = Vec::new();
        let mut types = Vec::new();
        let mut handles = Vec::new();
        let mut kinds = 0;
        for (index, &ty) in params.iter().enumerate() {
            if let Some(&(_, kind)) = resources
                .get(handles.len())
                .filter(|(param, _)| *param == index)
            {
                kinds |= u32::from(kind) << (2 * handles.len());
                handles.push(sources.next().expect("a direct handle is one i32"));
            } else {
                types.push(ty);
                values.extend(sources.by_ref().take(flat_limbs(ty).len()));
            }
        }
        let mut sequence = self
            .root(Root::value(&types, values))?
            .constant_i32(kinds)?;
        let count = handles.len();
        for handle in handles {
            sequence = sequence.map(1, |builder| builder.push(handle))?;
        }
        for _ in count..4 {
            sequence = sequence.constant_i32(0)?;
        }
        Ok(sequence)
    }

    fn finish(self) -> Result<Vec<EventBlock>, neo_wasm::WasmBuildError> {
        self.builder.finish()
    }
}

struct EntryInputs {
    next: usize,
}

impl EntryInputs {
    fn take(&mut self, words: usize, export: &FunctionExport) -> Result<u8, TemplateBuildError> {
        let input =
            u8::try_from(self.next).map_err(|_| TemplateBuildError::ExportArityOverflow {
                name: export.name.clone(),
            })?;
        self.next += words;
        u8::try_from(self.next)
            .map_err(|_| TemplateBuildError::ExportArityOverflow {
                name: export.name.clone(),
            })
            .map(|_| input)
    }
}

fn local_index(export: &FunctionExport, local: usize) -> Result<u8, TemplateBuildError> {
    u8::try_from(local).map_err(|_| TemplateBuildError::ExportArityOverflow {
        name: export.name.clone(),
    })
}

/// Bootstrap locals from entry inputs.
fn bootstrap_advice(
    export: &FunctionExport,
    inputs: &mut EntryInputs,
    locals: impl IntoIterator<Item = (usize, ValType)>,
    kind: &'static str,
) -> Result<Vec<EventBlock>, TemplateBuildError> {
    let mut builder = EventSequenceBuilder::advice();
    for (local, ty) in locals {
        let local_index = local_index(export, local)?;
        builder = match ty {
            ValType::I32 => builder.input_local_i32(inputs.take(1, export)?, local_index)?,
            ValType::I64 => builder.input_local_i64(inputs.take(2, export)?, local_index)?,
            ty => {
                return Err(TemplateBuildError::UnsupportedExportLocal {
                    name: export.name.clone(),
                    kind,
                    index: local,
                    ty,
                });
            }
        };
    }
    Ok(builder.finish()?)
}

/// Root over export parameters after `skip`; its InputLocal bindings also
/// initialize those parameter locals, so they need no separate bootstrap advice.
fn entry_arguments_root(
    export: &FunctionExport,
    inputs: &mut EntryInputs,
    skip: usize,
) -> Result<Root, TemplateBuildError> {
    let types = &export.params[skip.min(export.params.len())..];
    let mut sources = Vec::with_capacity(types.len());
    for (offset, ty) in types.iter().copied().enumerate() {
        let local = local_index(export, skip + offset)?;
        let limbs = match ty {
            ValType::I32 | ValType::I64 => flat_limbs(ty),
            ty => {
                return Err(TemplateBuildError::UnsupportedExportLocal {
                    name: export.name.clone(),
                    kind: "parameter",
                    index: skip + offset,
                    ty,
                });
            }
        };
        let input = inputs.take(limbs.len(), export)?;
        sources.extend(
            limbs
                .enumerate()
                .map(|(offset, limb)| SlotBinding::InputLocal {
                    input: input + offset as u8,
                    local,
                    limb,
                }),
        );
    }
    Ok(Root::value(types, sources))
}

/// Root over an export result.
fn export_result_root(export: &FunctionExport) -> Result<Root, TemplateBuildError> {
    let sources = match export.results.as_ref() {
        [] => Vec::new(),
        [ty @ (ValType::I32 | ValType::I64)] => flat_limbs(*ty)
            .map(|limb| SlotBinding::OutputElem { limb })
            .collect(),
        _ => {
            return Err(TemplateBuildError::UnsupportedExportResult {
                name: export.name.clone(),
                results: export.results.clone(),
            });
        }
    };
    Ok(Root::value(&export.results, sources))
}

fn return_exit_events(root: Root) -> Result<Vec<EventBlock>, TemplateBuildError> {
    Ok(Sequence::op(EventKind::Return).root(root)?.finish()?)
}

fn bootstrap_receiver(
    export: &FunctionExport,
    inputs: &mut EntryInputs,
) -> Result<Vec<EventBlock>, TemplateBuildError> {
    bootstrap_advice(export, inputs, [(0, ValType::I32)], "bootstrap local")
}

fn require_receiver(
    export: &FunctionExport,
    kind: ExportKind,
    receiver: &'static str,
) -> Result<(), TemplateBuildError> {
    if matches!(export.params.first(), Some(ValType::I32)) {
        Ok(())
    } else {
        Err(TemplateBuildError::InvalidUtxoExportReceiver {
            name: export.name.clone(),
            kind: kind.name(),
            receiver,
        })
    }
}

/// Storage record types from the matching `set-storage` export.
fn storage_record_types(
    kind: StorageKind,
    export: &FunctionExport,
    exports: &[FunctionExport],
) -> Result<Box<[ValType]>, TemplateBuildError> {
    // `set-storage` keeps the flat record as direct parameters; multi-result
    // `get-storage` instead returns an output-memory pointer.
    let (instance, _) = export
        .name
        .split_once('#')
        .expect("storage exports are instance-qualified");
    let sibling = format!("{instance}#{SET_STORAGE_EXPORT}");
    let setter = exports
        .iter()
        .find(|candidate| candidate.name == sibling)
        .ok_or_else(|| TemplateBuildError::MissingStorageSibling {
            name: export.name.clone(),
            sibling: sibling.clone(),
        })?;
    let record = match (kind, setter.params.as_ref()) {
        (StorageKind::Token { .. }, fields) | (StorageKind::Utxo, [ValType::I32, fields @ ..]) => {
            fields
        }
        (StorageKind::Utxo, _) => {
            return Err(TemplateBuildError::InvalidStorageExport {
                name: sibling,
                message: format!(
                    "expected an i32 context handle followed by the flat record, found {:?}",
                    setter.params
                ),
            });
        }
    };
    if setter.results.as_ref() != [ValType::I32] {
        return Err(TemplateBuildError::InvalidStorageExport {
            name: sibling,
            message: format!("expected one i32 result, found {:?}", setter.results),
        });
    }
    if let Some(ty) = record
        .iter()
        .find(|ty| !matches!(ty, ValType::I32 | ValType::I64))
    {
        return Err(TemplateBuildError::InvalidStorageExport {
            name: sibling,
            message: format!("unsupported flat storage field type {ty:?}"),
        });
    }
    Ok(record.into())
}

/// Canonical-ABI byte offsets for flat record fields.
fn record_field_offsets(types: &[ValType]) -> Vec<u32> {
    let mut cursor = 0_u32;
    types
        .iter()
        .map(|ty| {
            let size = match ty {
                ValType::I64 => 8,
                _ => 4,
            };
            let offset = cursor.div_ceil(size) * size;
            cursor = offset + size;
            offset
        })
        .collect()
}

/// Root over the record returned by `get-storage`.
fn get_storage_root(
    export: &FunctionExport,
    record: &[ValType],
) -> Result<Root, TemplateBuildError> {
    let result = match record {
        [ty] => *ty,
        _ => ValType::I32, // Pointer to a multi-field return record.
    };
    if export.params.as_ref() != [ValType::I32] || export.results.as_ref() != [result] {
        return Err(TemplateBuildError::InvalidStorageExport {
            name: export.name.clone(),
            message: format!(
                "expected (i32) -> {result:?}, found {:?} -> {:?}",
                export.params, export.results
            ),
        });
    }
    let sources = match record {
        [ty] => flat_limbs(*ty)
            .map(|limb| SlotBinding::OutputElem { limb })
            .collect(),
        record => record
            .iter()
            .zip(record_field_offsets(record))
            .flat_map(|(ty, offset)| {
                flat_limbs(*ty)
                    .enumerate()
                    .map(move |(index, _)| SlotBinding::MemoryRead32 {
                        base: MemoryBase::Output,
                        byte_offset: offset + index as u32 * 4,
                    })
            })
            .collect(),
    };
    Ok(Root::value(record, sources))
}

fn build_export_events(
    export: &FunctionExport,
    kind: ExportKind,
    exports: &[FunctionExport],
    effect_abi: Option<&EffectAbi>,
    script: Option<&ScriptAbi>,
) -> Result<ExportEvents, TemplateBuildError> {
    let mut inputs = EntryInputs { next: 0 };
    match kind {
        ExportKind::Constructor(constructor) => {
            require_receiver(export, kind, "utxo-context handle")?;
            // Same shape as a method entry, under the constructor identity
            // that the caller's `NewUtxo` commits to.
            let mut entry = Sequence::op(EventKind::EnterConstructor);
            for word in constructor.0 {
                entry = entry.constant_i32(word)?;
            }
            entry = entry.root(entry_arguments_root(export, &mut inputs, 1)?)?;
            let mut entry = entry.finish()?;
            entry.extend(bootstrap_receiver(export, &mut inputs)?);
            // Constructor returns expose no caller-local handle.
            Ok(ExportEvents {
                entry,
                exit: return_exit_events(Root::unit())?,
            })
        }
        ExportKind::Mint(constructor, interface) => {
            let mut entry = Sequence::op(EventKind::EnterMint);
            for word in constructor.0 {
                entry = entry.constant_i32(word)?;
            }
            let entry = entry
                .root(entry_arguments_root(export, &mut inputs, 0)?)?
                .constant_i32(interface)?
                .finish()?;
            Ok(ExportEvents {
                entry,
                exit: return_exit_events(Root::unit())?,
            })
        }
        ExportKind::EnterAttach(interface) => {
            if export.params.as_ref() != [ValType::I32, ValType::I32] || !export.results.is_empty()
            {
                return Err(TemplateBuildError::InvalidAttachExport(export.name.clone()));
            }
            let input = inputs.take(1, export)?;
            let mut entry = Sequence::op(EventKind::EnterAttach)
                .constant_i32(interface)?
                .map(1, |b| b.input_local_i32(input, 1))?
                .finish()?;
            entry.extend(bootstrap_receiver(export, &mut inputs)?);
            Ok(ExportEvents {
                entry,
                exit: return_exit_events(Root::unit())?,
            })
        }
        ExportKind::Method(method) => {
            require_receiver(export, kind, "resource receiver")?;
            let mut entry = Sequence::op(EventKind::EnterCall);
            for word in method.0 {
                entry = entry.constant_i32(word)?;
            }
            entry = entry.call_arguments(
                &export.params[1..],
                entry_arguments_root(export, &mut inputs, 1)?,
                &[],
            )?;
            let mut entry = entry.finish()?;
            entry.extend(bootstrap_receiver(export, &mut inputs)?);
            Ok(ExportEvents {
                entry,
                exit: return_exit_events(export_result_root(export)?)?,
            })
        }
        ExportKind::CoordinationScript => {
            // Same shape as a method entry, under the script identity: the
            // caller (a script import, or the transaction for the entry
            // script) commits to the identity and the argument root.
            let script = script.ok_or_else(|| TemplateBuildError::CoordinatorAbi {
                message: format!("script export {} has no identity", export.name),
            })?;
            let mut entry = Sequence::op(EventKind::EnterCall);
            for word in script.identity.0 {
                entry = entry.constant_i32(word)?;
            }
            let entry = entry
                .call_arguments(
                    &export.params,
                    entry_arguments_root(export, &mut inputs, 0)?,
                    &script.resources,
                )?
                .finish()?;
            Ok(ExportEvents {
                entry,
                exit: return_exit_events(export_result_root(export)?)?,
            })
        }
        ExportKind::GetStorage(storage_kind) => {
            require_receiver(export, kind, "resource receiver")?;
            let record = storage_record_types(storage_kind, export, exports)?;
            let entry = bootstrap_receiver(export, &mut inputs)?;
            let root = get_storage_root(export, &record)?;
            let exit = match storage_kind {
                StorageKind::Utxo => Sequence::op(EventKind::GetStorage).root(root)?,
                StorageKind::Token { interface } => Sequence::op(EventKind::GetTokenStorage)
                    .root(root)?
                    .constant_i32(interface)?,
            };
            Ok(ExportEvents {
                entry,
                exit: exit.finish()?,
            })
        }
        ExportKind::SetStorage(storage_kind) => {
            let fields = storage_record_types(storage_kind, export, exports)?;
            let first_field = export.params.len() - fields.len();
            let entry = Sequence::op(EventKind::SetStorage).root(entry_arguments_root(
                export,
                &mut inputs,
                first_field,
            )?)?;
            let mut entry = entry
                .constant_i32(u32::from(matches!(storage_kind, StorageKind::Token { .. })))?
                .constant_i32(match storage_kind {
                    StorageKind::Token { interface } => interface,
                    StorageKind::Utxo => 0,
                })?
                .finish()?;
            if storage_kind == StorageKind::Utxo {
                entry.extend(bootstrap_receiver(export, &mut inputs)?);
            }
            // The returned resource is not the coordinator-local binding.
            Ok(ExportEvents {
                entry,
                exit: Vec::new(),
            })
        }
        ExportKind::Burn => unreachable!("burn exports get no template"),
        ExportKind::Internal => Ok(ExportEvents {
            entry: Vec::new(),
            exit: Vec::new(),
        }),
        ExportKind::EffectHandler(effect) => {
            if export.params.first() != Some(&ValType::I32) {
                return Err(TemplateBuildError::InvalidEffectHandlerFrameId {
                    name: export.name.clone(),
                });
            }
            let frame_id = inputs.take(1, export)?;
            let mut entry = Sequence::op(EventKind::EnterEffectHandler)
                .map(1, |builder| builder.input_local_i32(frame_id, 0))?;
            for word in effect.0 {
                entry = entry.constant_i32(word)?;
            }
            entry = entry.root(entry_arguments_root(export, &mut inputs, 1)?)?;
            let entry = entry.finish()?;
            if export.results.as_ref() != [ValType::I32] {
                return Err(TemplateBuildError::InvalidEffectHandlerResult {
                    name: export.name.clone(),
                    results: export.results.clone(),
                });
            }
            let (status, result) = if let Some(abi) =
                effect_abi.filter(|abi| !abi.result.types.is_empty())
            {
                let sources = abi
                    .result
                    .lanes
                    .iter()
                    .map(|&(offset, width)| {
                        memory_read(MemoryBase::Output, abi.handler_value_offset + offset, width)
                    })
                    .collect();
                (
                    memory_read(MemoryBase::Output, 0, 1),
                    Root::value(&abi.result.types, sources),
                )
            } else {
                (SlotBinding::OutputElem { limb: Limb::Lo }, Root::unit())
            };
            let exit = Sequence::op(EventKind::ExitEffectHandler)
                .map(1, |builder| builder.push(status))?
                .root(result)?
                .finish()?;
            Ok(ExportEvents { entry, exit })
        }
    }
}

fn classify_import(
    import: &FunctionImport,
    abis: &CoordinatorAbis,
) -> Result<ImportKind, TemplateBuildError> {
    if import.module == SCRIPT_INTERFACE {
        return Err(TemplateBuildError::CoordinatorAbi {
            message: "script imports require component ABI metadata".into(),
        });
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
    if (import.module == BUILTIN_INTERFACE && import.field == "attach")
        || ((import.module.starts_with(SELF_INTERFACE_PREFIX)
            || import.module.starts_with("starstream:token/"))
            && import.field == "[method]token.attach")
    {
        return Ok(ImportKind::Attach);
    }
    if import.module == UTXO_CONTEXT_INTERFACE {
        return Ok(match import.field.as_str() {
            RESUME_METHOD => ImportKind::YieldBegin,
            IMPLEMENTS_METHOD => ImportKind::RegisterMethod,
            _ => ImportKind::Advice,
        });
    }
    let own = import.module.strip_prefix(SELF_INTERFACE_PREFIX);
    let typed = import
        .module
        .strip_prefix(TYPED_UTXO_INTERFACE_PREFIX)
        .or_else(|| import.module.strip_prefix("starstream:token/"));
    if let Some(resource) = own.or(typed) {
        let mint = import.field.strip_prefix("[static]token.").filter(|_| {
            abis.constructor_imports
                .get(&import.module)
                .is_some_and(|s| s.contains_key(&import.field))
        });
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
        return Ok(ImportKind::Advice);
    }
    if import.module == DYNAMIC_UTXO_INTERFACE {
        return Ok(ImportKind::CallMethod(method_hash_from_segment(
            &import.field,
        )?));
    }
    if import.module == BUILTIN_INTERFACE {
        return Ok(match import.field.as_str() {
            PUSH_EFFECT_HANDLER_FRAME => ImportKind::PushEffectHandlerFrame,
            ADD_EFFECT_HANDLER => ImportKind::AddEffectHandler,
            POP_EFFECT_HANDLER_FRAME => ImportKind::PopEffectHandlerFrame,
            _ => ImportKind::Advice,
        });
    }
    if let Some(abi) = import.module.strip_prefix(EFFECT_INTERFACE_PREFIX) {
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

fn build_import_template(
    import: &FunctionImport,
    abis: &CoordinatorAbis,
) -> Result<ImportEvents, TemplateBuildError> {
    let kind = classify_import(import, abis)?;
    let call = match kind {
        ImportKind::HasMethod => {
            require_signature(
                import,
                &[
                    ValType::I32,
                    ValType::I64,
                    ValType::I64,
                    ValType::I64,
                    ValType::I64,
                ],
                &[ValType::I32],
            )?;
            let mut seq = Sequence::op(EventKind::HasMethod).arg_i32(0)?;
            for i in 1..=4 {
                seq = seq.arg_i64(i)?;
            }
            let mut events = seq
                .map(1, |b| b.push(SlotBinding::ResultElem { limb: Limb::Lo }))?
                .finish()?;
            events.extend(
                EventSequenceBuilder::advice()
                    .push(SlotBinding::ResultElem { limb: Limb::Hi })?
                    .finish()?,
            );
            Ok(events)
        }
        ImportKind::Upcast => {
            require_signature(import, &[ValType::I32], &[ValType::I32])?;
            let mut events = Sequence::op(EventKind::Upcast)
                .arg_i32(0)?
                .map(1, |b| b.push(SlotBinding::ResultElem { limb: Limb::Lo }))?
                .finish()?;
            events.extend(
                EventSequenceBuilder::advice()
                    .push(SlotBinding::ResultElem { limb: Limb::Hi })?
                    .finish()?,
            );
            Ok(events)
        }
        ImportKind::Attach => {
            require_signature(import, &[ValType::I32, ValType::I32], &[])?;
            return Ok(ImportEvents {
                call: Sequence::op(EventKind::Attach)
                    .arg_i32(0)?
                    .arg_i32(1)?
                    .finish()?,
                return_: Some(
                    Sequence::op(EventKind::ReceiveCallResult)
                        .root(Root::unit())?
                        .finish()?,
                ),
            });
        }
        ImportKind::AssertSignedBy => {
            require_signature(import, &[ValType::I64], &[])?;
            Ok(Sequence::op(EventKind::AssertSignedBy)
                .arg_i64(0)?
                .finish()?)
        }
        ImportKind::YieldBegin => build_yield_begin_template(import),
        ImportKind::RegisterMethod => build_register_method_template(import),
        ImportKind::NewUtxo(constructor) => {
            return build_constructor_template(import, constructor, EventKind::NewUtxo);
        }
        ImportKind::Mint(constructor) => {
            return build_constructor_template(import, constructor, EventKind::Mint);
        }
        ImportKind::CallMethod(method) => return build_call_method_template(import, method),
        ImportKind::Advice => result_advice_events(import),
        ImportKind::Effect(effect) => return build_effect_template(import, effect),
        ImportKind::PushEffectHandlerFrame => {
            build_effect_scope_template(import, EventKind::PushEffectHandlerFrame, &[ValType::I32])
        }
        ImportKind::AddEffectHandler => {
            build_effect_scope_template(import, EventKind::AddEffectHandler, &[ValType::I64; 4])
        }
        ImportKind::PopEffectHandlerFrame => {
            build_effect_scope_template(import, EventKind::PopEffectHandlerFrame, &[])
        }
    }?;

    Ok(ImportEvents {
        call,
        return_: None,
    })
}

fn memory_read(base: MemoryBase, byte_offset: u32, width: u8) -> SlotBinding {
    match width {
        1 => SlotBinding::MemoryRead8 { base, byte_offset },
        2 => SlotBinding::MemoryRead16 { base, byte_offset },
        4 => SlotBinding::MemoryRead32 { base, byte_offset },
        _ => unreachable!("supported canonical ABI lane width"),
    }
}

fn build_coordinator_template(
    import: &FunctionImport,
    script: &ScriptAbi,
) -> Result<ImportEvents, TemplateBuildError> {
    let mut call = Sequence::op(EventKind::CallCoordinator);
    for word in script.identity.0 {
        call = call.constant_i32(word)?;
    }
    let call = call
        .call_arguments(
            &import.params,
            import_arguments_root(import, 0)?,
            &script.resources,
        )?
        .finish()?;
    let (result, high_lane) = import_result_root(import)?;
    let mut returned = Sequence::op(EventKind::ReceiveCallResult)
        .root(result)?
        .finish()?;
    returned.extend(high_lane);
    Ok(ImportEvents {
        call,
        return_: Some(returned),
    })
}

fn build_effect_template(
    import: &FunctionImport,
    effect: EffectIdentity,
) -> Result<ImportEvents, TemplateBuildError> {
    let mut call = Sequence::op(EventKind::RaiseEffect);
    for word in effect.0 {
        call = call.constant_i32(word)?;
    }
    let arguments = import_arguments_root(import, 0)?;
    let (result, high_lane) = import_result_root(import)?;
    call = call.root(arguments)?;

    let return_ = Sequence::op(EventKind::ResumeEffect);
    let mut return_events = return_.root(result)?.finish()?;
    return_events.extend(high_lane);
    Ok(ImportEvents {
        call: call.finish()?,
        return_: Some(return_events),
    })
}

/// Scope builtins return nothing, and every parameter is committed: the frame
/// id, or the effect hash as four i64 arguments split into low/high limbs.
fn build_effect_scope_template(
    import: &FunctionImport,
    kind: EventKind,
    params: &[ValType],
) -> Result<Vec<EventBlock>, TemplateBuildError> {
    if import.params.as_ref() != params || !import.results.is_empty() {
        return Err(TemplateBuildError::InvalidEffectScopeImport {
            field: import.field.clone(),
            params: import.params.clone(),
            results: import.results.clone(),
        });
    }
    let mut call = Sequence::op(kind);
    for (arg, ty) in (0..).zip(params) {
        call = match ty {
            ValType::I32 => call.arg_i32(arg)?,
            ValType::I64 => call.arg_i64(arg)?,
            // the function has only 3 callers and the types are fixed there
            _ => unreachable!("unsupported type"),
        };
    }
    Ok(call.finish()?)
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

/// Root over import arguments after `skip`.
fn import_arguments_root(import: &FunctionImport, skip: usize) -> Result<Root, TemplateBuildError> {
    let types = &import.params[skip.min(import.params.len())..];
    let mut sources = Vec::with_capacity(types.len());
    for (offset, ty) in types.iter().copied().enumerate() {
        let index = skip + offset;
        let arg = u8::try_from(index).map_err(|_| TemplateBuildError::FunctionArityOverflow {
            module: import.module.clone(),
            field: import.field.clone(),
        })?;
        let limbs = match ty {
            ValType::I32 | ValType::I64 => flat_limbs(ty),
            ty => {
                return Err(TemplateBuildError::UnsupportedImportParameter {
                    module: import.module.clone(),
                    field: import.field.clone(),
                    index,
                    ty,
                });
            }
        };
        sources.extend(limbs.map(|limb| SlotBinding::ArgElem { arg, limb }));
    }
    Ok(Root::value(types, sources))
}

/// Root over an import result and any required high-lane advice.
fn import_result_root(
    import: &FunctionImport,
) -> Result<(Root, Vec<EventBlock>), TemplateBuildError> {
    Ok(match import.results.as_ref() {
        [] => (Root::unit(), Vec::new()),
        [ValType::I32] => (
            Root::value(
                &import.results,
                vec![SlotBinding::ResultElem { limb: Limb::Lo }],
            ),
            EventSequenceBuilder::advice()
                .push(SlotBinding::ResultElem { limb: Limb::Hi })?
                .finish()?,
        ),
        [ValType::I64] => (
            Root::value(
                &import.results,
                vec![
                    SlotBinding::ResultElem { limb: Limb::Lo },
                    SlotBinding::ResultElem { limb: Limb::Hi },
                ],
            ),
            Vec::new(),
        ),
        _ => {
            return Err(TemplateBuildError::UnsupportedImportResult {
                module: import.module.clone(),
                field: import.field.clone(),
                results: import.results.clone(),
            });
        }
    })
}

fn build_constructor_template(
    import: &FunctionImport,
    constructor: ConstructorIdentity,
    kind: EventKind,
) -> Result<ImportEvents, TemplateBuildError> {
    if import.results.as_ref() != [ValType::I32] {
        return Err(TemplateBuildError::InvalidConstructorResult {
            module: import.module.clone(),
            field: import.field.clone(),
            results: import.results.clone(),
        });
    }

    let mut call = Sequence::op(kind);
    for word in constructor.0 {
        call = call.constant_i32(word)?;
    }
    let call = call.root(import_arguments_root(import, 0)?)?.finish()?;

    let mut return_events = Sequence::op(EventKind::ReceiveNewResourceHandle)
        .map(1, |builder| {
            builder.push(SlotBinding::ResultElem { limb: Limb::Lo })
        })?
        .finish()?;

    return_events.extend(
        EventSequenceBuilder::advice()
            .push(SlotBinding::ResultElem { limb: Limb::Hi })?
            .finish()?,
    );

    Ok(ImportEvents {
        call,
        return_: Some(return_events),
    })
}

fn build_yield_begin_template(
    import: &FunctionImport,
) -> Result<Vec<EventBlock>, TemplateBuildError> {
    // The receiver is advice-only.
    require_signature(import, &[ValType::I32], &[])?;
    Ok(Sequence::op(EventKind::YieldBegin).finish()?)
}

fn build_register_method_template(
    import: &FunctionImport,
) -> Result<Vec<EventBlock>, TemplateBuildError> {
    require_signature(
        import,
        &[
            ValType::I32,
            ValType::I64,
            ValType::I64,
            ValType::I64,
            ValType::I64,
        ],
        &[],
    )?;
    let mut sequence = Sequence::op(EventKind::RegisterMethod);
    for arg in 1..=4 {
        sequence = sequence.arg_i64(arg)?;
    }
    Ok(sequence.finish()?)
}

fn build_call_method_template(
    import: &FunctionImport,
    method: MethodSelector,
) -> Result<ImportEvents, TemplateBuildError> {
    if !matches!(import.params.first(), Some(ValType::I32)) {
        return Err(TemplateBuildError::InvalidMethodReceiver {
            module: import.module.clone(),
            field: import.field.clone(),
        });
    }
    let mut sequence = Sequence::op(EventKind::CallMethod).arg_i32(0)?;
    for word in method.0 {
        sequence = sequence.constant_i32(word)?;
    }
    sequence = sequence.root(import_arguments_root(import, 1)?)?;
    let call = sequence.finish()?;

    let mut return_ = Sequence::op(EventKind::ReceiveCallResult);
    let (result, high_lane) = import_result_root(import)?;
    return_ = return_.root(result)?;
    let mut return_events = return_.finish()?;
    return_events.extend(high_lane);
    Ok(ImportEvents {
        call,
        return_: Some(return_events),
    })
}

fn require_signature(
    import: &FunctionImport,
    params: &[ValType],
    results: &[ValType],
) -> Result<(), TemplateBuildError> {
    if import.params.as_ref() != params || import.results.as_ref() != results {
        return Err(TemplateBuildError::InvalidBuiltinSignature {
            module: import.module.clone(),
            field: import.field.clone(),
            params: import.params.clone(),
            results: import.results.clone(),
        });
    }
    Ok(())
}

fn result_advice_events(import: &FunctionImport) -> Result<Vec<EventBlock>, TemplateBuildError> {
    match import.results.len() {
        0 => Ok(Vec::new()),
        1 => Ok(EventSequenceBuilder::advice().result()?.finish()?),
        count => Err(TemplateBuildError::UnsupportedResultCount {
            module: import.module.clone(),
            field: import.field.clone(),
            count,
        }),
    }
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

fn parse_function_types(module: &[u8]) -> Result<Vec<FunctionSignature>, TemplateBuildError> {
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
                let Some((params, results)) = types.get(type_index as usize) else {
                    return Err(TemplateBuildError::MissingFunctionType {
                        module: import.module.to_owned(),
                        field: import.name.to_owned(),
                        type_index,
                    });
                };
                imports.push(FunctionImport {
                    fref: u32::try_from(imports.len() + 1).map_err(|_| {
                        TemplateBuildError::FunctionArityOverflow {
                            module: import.module.to_owned(),
                            field: import.name.to_owned(),
                        }
                    })?,
                    module: import.module.to_owned(),
                    field: import.name.to_owned(),
                    params: params.clone(),
                    results: results.clone(),
                });
            }
        }
    }

    Ok(imports)
}

fn parse_function_exports(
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
            let Some((params, results)) = types.get(type_index as usize) else {
                return Err(TemplateBuildError::MissingExportFunctionType { name, type_index });
            };
            if let Some(defined_index) = (index as usize).checked_sub(imported_function_count)
                && defined_index >= code_body_count
            {
                return Err(TemplateBuildError::MissingExportBody { name });
            }
            Ok(FunctionExport {
                index,
                name,
                params: params.clone(),
                results: results.clone(),
            })
        })
        .collect()
}

#[derive(Debug, thiserror::Error)]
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

    #[error("effect handler export `{name}` must return one i32 status, found {results:?}")]
    InvalidEffectHandlerResult {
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

    #[error("invalid component host-event bindings: {0}")]
    InvalidHostEventBindings(#[from] neo_wasm::WasmBuildError),

    #[error("failed to extract core Wasm program artifacts: {0}")]
    ProgramExtraction(#[from] neo_wasm::WasmProgramError),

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

#[cfg(test)]
mod tests {
    use neo_wasm::host_event_bindings::{
        ExportTemplate, ImportTemplate, absorbed_blocks, expand_export_entry, expand_export_exit,
        expand_import_events,
    };
    use starstream_interleaving_spec::MethodHash;
    use starstream_interleaving_spec::Trace;
    use starstream_interleaving_spec::{Out, ResourceArguments, ResourceHandle, Step};

    use super::*;

    #[test]
    fn script_imports_without_metadata_are_not_advice() {
        let wasm = wat::parse_str(
            r#"(module
            (import "starstream:contract/scripts" "helper" (func $helper))
            (func (export "main") (call $helper)))"#,
        )
        .unwrap();
        assert!(matches!(
            build_component_templates(&wasm, &["main"], &[0; 32]),
            Err(TemplateBuildError::CoordinatorAbi { .. })
        ));
    }

    fn method_hash(name: &str) -> MethodHash {
        let digest = Sha256::digest(name.as_bytes());
        let mut words = [0; METHOD_WORDS];
        for (word, bytes) in words.iter_mut().zip(digest.chunks_exact(4)) {
            *word = u32::from_le_bytes(bytes.try_into().unwrap());
        }
        MethodHash(words)
    }

    fn limbs(value: u64) -> (u32, u32) {
        (value as u32, (value >> 32) as u32)
    }

    /// Identity of a script in these fixtures. Core modules carry no
    /// component metadata, so the tests supply identities directly.
    fn script_identity(name: &str) -> crate::ScriptIdentity {
        method_hash(&format!("script:{name}"))
    }

    /// Digest the fixtures are loaded under.
    const CONTRACT_DIGEST: [u8; 32] = [0xc0; 32];

    /// Identity of the `counter` fixture's `new` constructor.
    fn counter_constructor() -> ConstructorIdentity {
        hash_constructor(&CONTRACT_DIGEST, "counter", "new", &[ValType::I64], None).unwrap()
    }

    fn try_build(wasm: &[u8], scripts: &[&str]) -> Result<ComponentTemplates, TemplateBuildError> {
        let abis = CoordinatorAbis {
            exports: scripts
                .iter()
                .map(|name| {
                    (
                        name.to_string(),
                        ScriptAbi {
                            identity: script_identity(name),
                            resources: Vec::new(),
                        },
                    )
                })
                .collect(),
            contract_digest: CONTRACT_DIGEST,
            ..Default::default()
        };
        build_templates(wasm, scripts, &abis)
    }

    fn build(wat: &str, scripts: &[&str]) -> ComponentTemplates {
        try_build(&wat::parse_str(wat).unwrap(), scripts).unwrap()
    }

    fn import<'a>(
        templates: &'a ComponentTemplates,
        module: &str,
        field: &str,
    ) -> (u32, &'a ImportTemplate) {
        let fref = templates.import_fref(module, field).unwrap();
        (fref, &templates.bindings.imports[&fref])
    }

    fn export<'a>(templates: &'a ComponentTemplates, name: &str) -> (u32, &'a ExportTemplate) {
        let fref = templates.export_fref(name).unwrap();
        (fref, &templates.bindings.exports[&fref])
    }

    /// Decode the transcript of one import call.
    fn call(
        templates: &ComponentTemplates,
        module: &str,
        field: &str,
        args: &[(u32, u32)],
        result: Option<(u32, u32)>,
    ) -> Trace {
        let (_, template) = import(templates, module, field);
        let expanded = expand_import_events(template, args, result, &[], &[]).unwrap();
        let call_len = template.events.len();
        let blocks = absorbed_blocks(&template.events, &expanded[..call_len]).unwrap();
        let mut trace = crate::decode_tagged_blocks(&blocks, &mut std::iter::empty()).unwrap();
        if let Some(return_events) = &template.return_events {
            let blocks = absorbed_blocks(return_events, &expanded[call_len..]).unwrap();
            trace.0.extend(
                crate::decode_tagged_blocks(&blocks, &mut std::iter::empty())
                    .unwrap()
                    .0,
            );
        }
        trace
    }

    /// Decode the entry transcript of one export turn.
    fn enter(templates: &ComponentTemplates, name: &str, inputs: &[u64]) -> Trace {
        let (_, template) = export(templates, name);
        let expanded = expand_export_entry(template, inputs).unwrap();
        let blocks = absorbed_blocks(&template.entry, &expanded).unwrap();
        crate::decode_tagged_blocks(&blocks, &mut [ResourceHandle(0)].into_iter()).unwrap()
    }

    /// Decode the exit transcript of one export turn.
    fn exit(
        templates: &ComponentTemplates,
        name: &str,
        output: Option<(u32, u32)>,
        memory_reads: &[u32],
    ) -> Trace {
        let (_, template) = export(templates, name);
        let expanded = expand_export_exit(template, output, memory_reads).unwrap();
        let blocks = absorbed_blocks(&template.exit, &expanded).unwrap();
        crate::decode_tagged_blocks(&blocks, &mut std::iter::empty()).unwrap()
    }

    /// Bootstrap writes of an export entry: `(input, local, hi lane)`.
    fn bootstrap_writes(template: &ExportTemplate) -> Vec<(u8, u8, bool)> {
        template
            .entry
            .iter()
            .filter(|event| !event.absorb)
            .flat_map(|event| event.block)
            .filter_map(|slot| match slot {
                SlotBinding::InputLocal { input, local, limb } => {
                    Some((input, local, limb == Limb::Hi))
                }
                _ => None,
            })
            .collect()
    }

    const CORE_WASM_FIXTURE: &str = r#"
        (module
          (import "starstream:std/utxo-context" "[method]utxo-context.resume"
            (func (param i32)))
          (import "starstream:std/utxo-context" "[method]utxo-context.implements-method"
            (func (param i32 i64 i64 i64 i64)))
          (import "starstream:std/builtin" "[method]utxo.has-method"
            (func (param i32 i64 i64 i64 i64) (result i32)))
          (import "starstream:self/counter" "[static]utxo.new" (func (param i64) (result i32)))
          (import "starstream:self/counter" "[method]utxo.add" (func (param i32 i64)))
          (import "starstream:self/counter" "[method]utxo.read" (func (param i32) (result i32)))
          (import "starstream:contract/dynamic-utxo" "poke" (func (param i32 i32 i32)))
          (func (export "counter#[static]utxo.new") (param i32 i64) (result i32) (local i64)
            i32.const 0)
          (func (export "counter#[method]utxo.add") (param i32 i64) (local i32))
          (func (export "counter#[method]utxo.read") (param i32) (result i32)
            i32.const 41)
          (func (export "counter#get-storage") (param i32) (result i32)
            i32.const 8)
          (func (export "counter#set-storage") (param i32 i32 i64 i64) (result i32)
            i32.const 0)
          (func (export "example") (param i32 i64) (local i32))
          (func (export "example_unit"))
          (memory (export "memory") 1 1))
    "#;

    fn counter() -> ComponentTemplates {
        build(CORE_WASM_FIXTURE, &["example", "example_unit"])
    }

    #[test]
    fn method_names_are_hashed_in_starstream_spelling() {
        assert_eq!(
            method_hash_from_name("plus-chips"),
            method_hash("plus_chips")
        );
        assert_eq!(method_hash_from_name("add"), method_hash("add"));
    }

    const EFFECT_WASM_FIXTURE: &str = r#"
        (module
          (import "starstream:effects/foo" "hello" (func $effect))
          (func (export "main") call $effect)
          (func (export "starstream:effect-handler/foo#hello") (param i32) (result i32)
            i32.const 1))
    "#;

    #[test]
    fn effect_templates_split_raise_from_resume_and_bind_handler_status() {
        let templates = build(EFFECT_WASM_FIXTURE, &["main"]);
        let (_, import) = import(&templates, "starstream:effects/foo", "hello");
        let return_events = import.return_events.as_ref().unwrap();
        let expanded = expand_import_events(import, &[], None, &[], &[]).unwrap();
        let call_blocks =
            absorbed_blocks(&import.events, &expanded[..import.events.len()]).unwrap();
        let return_blocks =
            absorbed_blocks(return_events, &expanded[import.events.len()..]).unwrap();
        let effect = effect_hash_from_names("foo", "hello");
        assert_eq!(
            crate::decode_tagged_blocks(&call_blocks, &mut std::iter::empty()).unwrap(),
            Trace::new([Step::RaiseEffect {
                effect,
                arguments: StarstreamValue::UNIT_VALUE,
            }])
        );
        assert_eq!(
            crate::decode_tagged_blocks(&return_blocks, &mut std::iter::empty()).unwrap(),
            Trace::new([Step::ResumeEffect {
                result: StarstreamValue::UNIT_VALUE.into(),
            }])
        );
        assert_eq!(
            enter(&templates, "starstream:effect-handler/foo#hello", &[3]),
            Trace::new([Step::EnterEffectHandler {
                frame_id: 3,
                effect,
                arguments: StarstreamValue::UNIT_VALUE,
            }])
        );
        assert_eq!(
            exit(
                &templates,
                "starstream:effect-handler/foo#hello",
                Some((1, 0)),
                &[],
            ),
            Trace::new([Step::ExitEffectHandler {
                handled: true,
                result: StarstreamValue::UNIT_VALUE.into(),
            }])
        );
    }

    #[test]
    fn effect_id_matches_multiword_wit_imports_handlers_and_registrations() {
        let templates = build(
            r#"(module
              (import "starstream:effects/my-abi" "my-effect" (func))
              (import "starstream:std/builtin" "add-effect-handler"
                (func (param i64 i64 i64 i64)))
              (func (export "starstream:effect-handler/my-abi#my-effect")
                (param i32) (result i32)
                i32.const 1))"#,
            &[],
        );
        // Match the runtime's four u64 arguments, flattened to low/high limbs.
        let digest = Sha256::digest("my-abi#my-effect");
        let words: [u32; 8] = std::array::from_fn(|i| {
            u32::from_le_bytes(digest[i * 4..i * 4 + 4].try_into().unwrap())
        });
        let effect = MethodHash(words);
        assert_eq!(
            call(
                &templates,
                "starstream:effects/my-abi",
                "my-effect",
                &[],
                None
            ),
            Trace::new([
                Step::RaiseEffect {
                    effect,
                    arguments: StarstreamValue::UNIT_VALUE
                },
                Step::ResumeEffect {
                    result: StarstreamValue::UNIT_VALUE.into()
                }
            ])
        );
        let args: Vec<_> = words
            .chunks_exact(2)
            .map(|pair| (pair[0], pair[1]))
            .collect();
        assert_eq!(
            call(
                &templates,
                "starstream:std/builtin",
                "add-effect-handler",
                &args,
                None
            ),
            Trace::new([Step::AddEffectHandler { effect }])
        );
        assert_eq!(
            enter(
                &templates,
                "starstream:effect-handler/my-abi#my-effect",
                &[9]
            ),
            Trace::new([Step::EnterEffectHandler {
                frame_id: 9,
                effect,
                arguments: StarstreamValue::UNIT_VALUE
            }])
        );
    }

    #[test]
    fn effect_scope_builtins_commit_their_parameters() {
        let templates = build(
            r#"(module
              (import "starstream:std/builtin" "push-effect-handler-frame" (func (param i32)))
              (import "starstream:std/builtin" "pop-effect-handler-frame" (func)))"#,
            &[],
        );
        for frame_id in [0, 7, u32::MAX] {
            assert_eq!(
                call(
                    &templates,
                    "starstream:std/builtin",
                    "push-effect-handler-frame",
                    &[(frame_id, 0)],
                    None
                ),
                Trace::new([Step::PushEffectHandlerFrame { frame_id }])
            );
        }
        assert_eq!(
            call(
                &templates,
                "starstream:std/builtin",
                "pop-effect-handler-frame",
                &[],
                None
            ),
            Trace::new([Step::PopEffectHandlerFrame])
        );
    }

    #[test]
    fn signer_import_records_the_full_key() {
        let templates = build(
            r#"(module (import "starstream:std/ledger" "assert-transaction-signed-by" (func (param i64))))"#,
            &[],
        );
        assert_eq!(
            call(
                &templates,
                "starstream:std/ledger",
                "assert-transaction-signed-by",
                &[(17, 42)],
                None
            ),
            Trace::new([Step::AssertSignedBy {
                key: (42 << 32) | 17
            }])
        );
    }

    #[test]
    fn effect_handler_arguments_follow_the_frame_id() {
        let templates = build(
            r#"(module
              (func (export "starstream:effect-handler/foo#hello")
                (param i32 i64 i32) (result i32)
                i32.const 1))"#,
            &[],
        );
        let wide = 4294967298_u64;
        assert_eq!(
            enter(
                &templates,
                "starstream:effect-handler/foo#hello",
                &[5, wide & 0xffff_ffff, wide >> 32, 7]
            ),
            Trace::new([Step::EnterEffectHandler {
                frame_id: 5,
                effect: effect_hash_from_names("foo", "hello"),
                arguments: flat_value_root(&[ValType::I64, ValType::I32], &[wide, 7]),
            }])
        );
    }

    #[test]
    fn effect_scope_builtins_and_handlers_reject_incompatible_signatures() {
        for wat in [
            r#"(import "starstream:std/builtin" "push-effect-handler-frame" (func (param i64)))"#,
            r#"(import "starstream:std/builtin" "add-effect-handler" (func (param i64 i64 i64)))"#,
            r#"(import "starstream:std/builtin" "pop-effect-handler-frame"
                (func (result i32)))"#,
        ] {
            let wasm = wat::parse_str(format!("(module {wat})")).unwrap();
            assert!(matches!(
                try_build(&wasm, &[]),
                Err(TemplateBuildError::InvalidEffectScopeImport { .. })
            ));
        }
        let wasm = wat::parse_str(
            r#"(module (func (export "starstream:effect-handler/foo#hello") (result i32)
                i32.const 1))"#,
        )
        .unwrap();
        assert!(matches!(
            try_build(&wasm, &[]),
            Err(TemplateBuildError::InvalidEffectHandlerFrameId { .. })
        ));
    }

    #[test]
    fn flat_roots_are_inline_up_to_four_words_and_hashed_beyond() {
        assert_eq!(flat_value_root(&[], &[]), StarstreamValue::UNIT_VALUE);
        assert_eq!(
            flat_value_root(&[ValType::I64], &[55 | (7 << 32)]),
            StarstreamValue([55, 7, 0, 0])
        );
        assert_eq!(
            flat_value_root(&[ValType::I64, ValType::I64], &[1, 2]),
            StarstreamValue([1, 0, 2, 0])
        );
        let wide = [ValType::I32, ValType::I64, ValType::I64];
        assert_eq!(
            flat_value_root(&wide, &[1, 20, 30]).0,
            opaque_value_root(value_schema(&wide), &[1, 20, 0, 30, 0]).unwrap()
        );
    }

    #[test]
    fn constructor_roots_keep_resource_after_four_words() {
        for words in 0..=6 {
            let mut types = vec![ValType::I64; words / 2];
            if words % 2 != 0 {
                types.push(ValType::I32);
            }
            let params = types
                .iter()
                .map(|ty| if *ty == ValType::I64 { "i64" } else { "i32" })
                .collect::<Vec<_>>()
                .join(" ");
            let templates = build(
                &format!(
                    r#"(module (import "starstream:self/counter" "[static]utxo.new"
                        (func (param {params}) (result i32))))"#
                ),
                &[],
            );
            let values = types
                .iter()
                .map(|ty| {
                    if *ty == ValType::I64 {
                        13 | (7 << 32)
                    } else {
                        11
                    }
                })
                .collect::<Vec<_>>();
            let args = values.iter().copied().map(limbs).collect::<Vec<_>>();
            assert_eq!(
                call(
                    &templates,
                    "starstream:self/counter",
                    "[static]utxo.new",
                    &args,
                    Some((42, 0)),
                ),
                Trace::new([
                    Step::NewUtxo {
                        constructor: hash_constructor(
                            &CONTRACT_DIGEST,
                            "counter",
                            "new",
                            &types,
                            None
                        )
                        .unwrap(),
                        arguments: flat_value_root(&types, &values),
                    },
                    Step::ReceiveNewResourceHandle {
                        resource: Out(ResourceHandle(42)),
                    },
                ]),
                "{words}-word arguments must leave the resource in its fixed slot",
            );
        }
    }

    #[test]
    fn constructor_identity_binds_contract_utxo_and_name() {
        let identity = counter_constructor();
        assert_ne!(
            identity,
            hash_constructor(&[0; 32], "counter", "new", &[ValType::I64], None).unwrap()
        );
        assert_ne!(
            identity,
            hash_constructor(&CONTRACT_DIGEST, "other", "new", &[ValType::I64], None).unwrap()
        );
        assert_ne!(
            identity,
            hash_constructor(&CONTRACT_DIGEST, "counter", "other", &[ValType::I64], None).unwrap()
        );
        // Lengths frame the names, so they cannot be re-split.
        assert_ne!(
            hash_constructor(&CONTRACT_DIGEST, "ab", "c", &[ValType::I64], None).unwrap(),
            hash_constructor(&CONTRACT_DIGEST, "a", "bc", &[ValType::I64], None).unwrap()
        );
    }

    #[test]
    fn typed_constructor_import_requires_the_target_contract() {
        // A core module carries no `external-id` for the imported UTXO.
        let wasm = wat::parse_str(
            r#"(module (import "starstream:utxo/counter" "[static]utxo.new"
                (func (param i64) (result i32))))"#,
        )
        .unwrap();
        assert!(matches!(
            try_build(&wasm, &[]),
            Err(TemplateBuildError::CoordinatorAbi { message })
                if message == "typed resource import counter has no external-id"
        ));
    }

    #[test]
    fn constructor_boundary_commits_the_same_identity_and_root_on_both_sides() {
        let templates = counter();
        let arguments = flat_value_root(&[ValType::I64], &[55]);
        assert_eq!(
            call(
                &templates,
                "starstream:self/counter",
                "[static]utxo.new",
                &[limbs(55)],
                Some((7, 0))
            ),
            Trace::new([
                Step::NewUtxo {
                    constructor: counter_constructor(),
                    arguments: arguments.clone(),
                },
                Step::ReceiveNewResourceHandle {
                    resource: Out(ResourceHandle(7)),
                },
            ])
        );
        // Entry inputs: the i64 argument's limbs, then the context handle.
        let (_, template) = export(&templates, "counter#[static]utxo.new");
        assert_eq!(template.entry_input_count, 3);
        assert_eq!(bootstrap_writes(template), [(2, 0, false)]);
        assert_eq!(
            enter(&templates, "counter#[static]utxo.new", &[55, 0, 3]),
            Trace::new([Step::EnterConstructor {
                constructor: counter_constructor(),
                arguments
            }])
        );
        assert_eq!(
            exit(&templates, "counter#[static]utxo.new", Some((0, 0)), &[]),
            Trace::new([Step::Return {
                result: Out(StarstreamValue::UNIT_VALUE)
            }])
        );
    }

    #[test]
    fn method_boundary_commits_method_words_and_matching_roots() {
        let templates = counter();
        let method = method_hash("add");
        let arguments = flat_value_root(&[ValType::I64], &[13]);
        let (_, template) = import(&templates, "starstream:self/counter", "[method]utxo.add");
        let expanded =
            expand_import_events(template, &[(7, 0), limbs(13)], None, &[], &[]).unwrap();
        assert_eq!(
            absorbed_blocks(&template.events, &expanded[..template.events.len()])
                .unwrap()
                .len(),
            2,
            "the call side commits the tag, resource, method, and arguments"
        );
        assert_eq!(
            call(
                &templates,
                "starstream:self/counter",
                "[method]utxo.add",
                &[(7, 0), limbs(13)],
                None
            ),
            Trace::new([
                Step::CallMethod {
                    resource: ResourceHandle(7),
                    method,
                    arguments: arguments.clone(),
                },
                Step::ReceiveCallResult {
                    result: Out(StarstreamValue::UNIT_VALUE),
                },
            ])
        );
        let (_, template) = export(&templates, "counter#[method]utxo.add");
        assert_eq!(bootstrap_writes(template), [(2, 0, false)]);
        assert_eq!(
            enter(&templates, "counter#[method]utxo.add", &[13, 0, 0]),
            Trace::new([Step::EnterCall {
                resources: ResourceArguments::EMPTY,
                method,
                arguments
            }])
        );
    }

    #[test]
    fn i32_results_commit_one_word_on_both_sides() {
        let templates = counter();
        let result = flat_value_root(&[ValType::I32], &[41]);
        let Trace(steps) = call(
            &templates,
            "starstream:self/counter",
            "[method]utxo.read",
            &[(7, 0)],
            Some((41, 0)),
        );
        let [
            Step::CallMethod { .. },
            Step::ReceiveCallResult {
                result: Out(called),
                ..
            },
        ] = steps.as_slice()
        else {
            panic!("{steps:?}");
        };
        assert_eq!(*called, result);
        assert_eq!(
            exit(&templates, "counter#[method]utxo.read", Some((41, 0)), &[]),
            Trace::new([Step::Return {
                result: Out(result)
            }])
        );
    }

    #[test]
    fn dynamic_utxo_imports_are_method_calls() {
        let templates = counter();
        let arguments = flat_value_root(&[ValType::I32, ValType::I32], &[1, 2]);
        assert_eq!(
            call(
                &templates,
                "starstream:contract/dynamic-utxo",
                "poke",
                &[(7, 0), (1, 0), (2, 0)],
                None
            ),
            Trace::new([
                Step::CallMethod {
                    resource: ResourceHandle(7),
                    method: method_hash("poke"),
                    arguments,
                },
                Step::ReceiveCallResult {
                    result: Out(StarstreamValue::UNIT_VALUE),
                },
            ])
        );
    }

    #[test]
    fn builtin_has_method_binds_receiver_selector_and_result() {
        let templates = counter();
        let method = method_hash("add");
        let mut args = vec![(17, 0)];
        args.extend(method.0.chunks_exact(2).map(|pair| (pair[0], pair[1])));
        for present in [false, true] {
            assert_eq!(
                call(
                    &templates,
                    "starstream:std/builtin",
                    "[method]utxo.has-method",
                    &args,
                    Some((u32::from(present), 0))
                ),
                Trace::new([Step::HasMethod {
                    resource: ResourceHandle(17),
                    method,
                    present: present.into()
                }])
            );
        }
    }

    #[test]
    fn utxo_context_calls_are_yield_and_register_events() {
        let templates = counter();
        assert_eq!(
            call(
                &templates,
                "starstream:std/utxo-context",
                "[method]utxo-context.resume",
                &[(3, 0)],
                None
            ),
            Trace::new([Step::YieldBegin])
        );
        let method = method_hash("add");
        let mut args = vec![(3, 0)];
        args.extend(method.0.chunks_exact(2).map(|pair| (pair[0], pair[1])));
        assert_eq!(
            call(
                &templates,
                "starstream:std/utxo-context",
                "[method]utxo-context.implements-method",
                &args,
                None
            ),
            Trace::new([Step::RegisterMethod { method }])
        );
    }

    #[test]
    fn utxo_get_storage_reads_both_limbs_of_a_direct_i64_result() {
        let templates = build(
            r#"(module
                (func (export "counter#set-storage") (param i32 i64) (result i32) i32.const 0)
                (func (export "counter#get-storage") (param i32) (result i64) i64.const 0))"#,
            &[],
        );
        assert_eq!(
            exit(
                &templates,
                "counter#get-storage",
                Some((0x55667788, 0x11223344)),
                &[]
            ),
            Trace::new([Step::GetStorage {
                storage: Out(flat_value_root(&[ValType::I64], &[0x1122334455667788]))
            }])
        );
    }

    #[test]
    fn storage_exports_commit_the_record_root() {
        let templates = counter();
        let record = [ValType::I32, ValType::I64, ValType::I64];
        let storage = flat_value_root(&record, &[1, 20, 30]);
        // get-storage writes the record behind its result pointer: an i32 at
        // offset 0 and two i64s at offsets 8 and 16.
        let (_, template) = export(&templates, "counter#get-storage");
        assert_eq!(bootstrap_writes(template), [(0, 0, false)]);
        assert_eq!(
            exit(
                &templates,
                "counter#get-storage",
                Some((8, 0)),
                &[1, 20, 0, 30, 0]
            ),
            Trace::new([Step::GetStorage {
                storage: Out(storage.clone())
            }])
        );
        // set-storage receives the same record as flat parameters after the
        // context handle.
        let (_, template) = export(&templates, "counter#set-storage");
        assert_eq!(template.entry_input_count, 6);
        assert_eq!(bootstrap_writes(template), [(5, 0, false)]);
        assert_eq!(
            enter(&templates, "counter#set-storage", &[1, 20, 0, 30, 0, 3]),
            Trace::new([Step::SetStorage {
                kind: starstream_interleaving_spec::StorageKind::Utxo,
                storage,
                // TODO: review
                entry_handle: ResourceHandle(0),
            }])
        );
    }

    #[test]
    fn coordination_scripts_commit_their_identity_and_arguments_on_entry() {
        let templates = counter();
        // The entry event binds the parameters, which therefore need no
        // separate (uncommitted) bootstrap advice.
        let (_, template) = export(&templates, "example");
        assert!(template.entry.iter().all(|event| event.absorb));
        assert_eq!(template.entry_input_count, 3);
        let (lo, hi) = limbs(0x1234_5678_9abc_def0);
        assert_eq!(
            enter(&templates, "example", &[7, u64::from(lo), u64::from(hi)]),
            Trace::new([Step::EnterCall {
                resources: ResourceArguments::EMPTY,
                method: script_identity("example"),
                arguments: flat_value_root(
                    &[ValType::I32, ValType::I64],
                    &[7, 0x1234_5678_9abc_def0]
                ),
            }])
        );
        assert_eq!(
            exit(&templates, "example", None, &[]),
            Trace::new([Step::Return {
                result: Out(StarstreamValue::UNIT_VALUE)
            }])
        );
        assert_eq!(
            enter(&templates, "example_unit", &[]),
            Trace::new([Step::EnterCall {
                resources: ResourceArguments::EMPTY,
                method: script_identity("example_unit"),
                arguments: StarstreamValue::UNIT_VALUE,
            }])
        );
    }

    #[test]
    fn rejects_plain_exports_outside_the_coordination_allowlist() {
        let error = try_build(&wat::parse_str(CORE_WASM_FIXTURE).unwrap(), &["example"])
            .err()
            .unwrap();
        assert!(
            matches!(error, TemplateBuildError::UnclassifiedFunctionExport { ref name } if name == "example_unit"),
            "{error}"
        );
    }

    #[test]
    fn rejects_missing_coordination_allowlist_entries() {
        let error = try_build(
            &wat::parse_str(CORE_WASM_FIXTURE).unwrap(),
            &["example", "example_unit", "missing"],
        )
        .err()
        .unwrap();
        assert!(
            matches!(error, TemplateBuildError::MissingCoordinationExport { ref name } if name == "missing"),
            "{error}"
        );
    }

    #[test]
    fn rejects_constructor_exports_without_a_context_handle() {
        let wat = r#"
            (module
              (func (export "counter#[static]utxo.new") (param i64) (result i32) i32.const 0)
              (func (export "example")))
        "#;
        let error = try_build(&wat::parse_str(wat).unwrap(), &["example"])
            .err()
            .unwrap();
        assert!(
            matches!(error, TemplateBuildError::InvalidUtxoExportReceiver { .. }),
            "{error}"
        );
    }
}
