//! Coordination-script and UTXO-constructor identities from component metadata.
//!
//! Coordinator calls can pass scalar arguments or up to four direct
//! resource handles alongside direct values. Their WIT signature fixes the
//! kinds and order of the handle slots in both caller and callee events.
//!
//! Entry events commit to core Wasm values. A signature that passes a pointer
//! (lists, strings, or more flat values than the canonical ABI passes directly)
//! would commit to an address rather than its contents, so it is rejected.
//!
//! The callee's contract digest is supplied by the contract loader (a contract cannot
//! embed its own content hash). Future proof composition must authenticate that
//! digest against the callee program; matching event identities alone is not enough.
//!
//! A constructor identity binds the contract digest, the UTXO export and the
//! constructor name and its ordered user-parameter types.
use core::array;

use std::collections::{BTreeMap, BTreeSet, HashSet};

use sha2::{Digest, Sha256};
use starstream_types::parse_digest;
use wasm_encoder::Encode;
use wit_parser::abi::{AbiVariant, FlatTypes, WasmType};
use wit_parser::{Function, InterfaceId, Resolve, Type, TypeDefKind, WorldId, WorldItem};

use crate::classify::{
    CONSTRUCTOR_PREFIX, DYNAMIC_UTXO_INTERFACE, EFFECT_HANDLER_INTERFACE_PREFIX,
    EFFECT_INTERFACE_PREFIX, METHOD_PREFIX,
};
use crate::{ConstructorIdentity, ScriptIdentity, TemplateBuildError, TypeIdentity};

// TODO: there probably should be a shared crate with all these constants, but
// currently the compiler hardcodes this
pub(crate) const SCRIPT_INTERFACE: &str = "starstream:contract/scripts";
pub(crate) const TYPED_UTXO_INTERFACE_PREFIX: &str = "starstream:utxo/";

type ConstructorSignatures = BTreeMap<String, BTreeMap<String, [u8; 32]>>;

pub(crate) struct ScriptAbi {
    pub identity: ScriptIdentity,
    /// Core parameter index and kind (UTXO=1, token=2), in WIT order.
    #[cfg(feature = "prover")]
    pub resources: Vec<(usize, u8)>,
}

#[derive(Default)]
pub(crate) struct CoordinatorAbis {
    pub imports: BTreeMap<String, ScriptAbi>,
    pub exports: BTreeMap<String, ScriptAbi>,
    /// Constructor parameter signatures keyed by the core interface and field names.
    pub constructor_imports: ConstructorSignatures,
    pub constructor_exports: ConstructorSignatures,
    pub token_interfaces: BTreeSet<String>,
    pub is_component: bool,
    /// Digest of this contract for its `starstream:self` constructors.
    pub contract_digest: [u8; 32],
    /// Contract digests keyed by the full typed UTXO or token import name.
    pub resource_contracts: BTreeMap<String, [u8; 32]>,
    /// Effect imports whose result, and effect handler exports whose
    /// parameters or result, hold a handle or pass through memory.
    pub unsupported_effects: HashSet<String>,
}

fn error(message: impl Into<String>) -> TemplateBuildError {
    TemplateBuildError::CoordinatorAbi {
        message: message.into(),
    }
}

pub(super) fn decode_contract_digest(id: &str) -> Result<[u8; 32], TemplateBuildError> {
    parse_digest(id).map_err(|e| error(format!("invalid script contract digest: {e}")))
}

impl CoordinatorAbis {
    pub fn constructor_signature(
        &self,
        signatures: &ConstructorSignatures,
        interface: &str,
        field: &str,
    ) -> Result<Option<[u8; 32]>, TemplateBuildError> {
        let signature = signatures.get(interface).and_then(|s| s.get(field));
        if self.is_component && signature.is_none() {
            return Err(error(format!(
                "missing constructor ABI for {interface}#{field}"
            )));
        }
        Ok(signature.copied())
    }

    pub fn decode(
        wasm: &[u8],
        exports: &[&str],
        contract_digest: &[u8; 32],
    ) -> Result<Self, TemplateBuildError> {
        let (resolve, world) = if wasmparser::Parser::is_core_wasm(wasm) {
            let (_, metadata) = wit_component::metadata::decode(wasm)
                .map_err(|e| error(format!("could not decode coordinator metadata: {e:#}")))?;
            (metadata.resolve, metadata.world)
        } else {
            match wit_parser::decoding::decode(wasm)
                .map_err(|e| error(format!("could not decode coordinator types: {e:#}")))?
            {
                wit_parser::decoding::DecodedWasm::Component(resolve, world) => (resolve, world),
                _ => return Err(error("expected a component")),
            }
        };
        reject_nested_handles(&resolve, world)?;
        let mut abis = Self {
            contract_digest: *contract_digest,
            is_component: !wasmparser::Parser::is_core_wasm(wasm),
            ..Self::default()
        };
        let mut types =
            crate::constructor_types::ConstructorTypes::new(&resolve, world, contract_digest);
        for (key, item) in &resolve.worlds[world].imports {
            let name = resolve.name_world_key(key);
            if (name.starts_with("starstream:self/")
                || name.starts_with(TYPED_UTXO_INTERFACE_PREFIX)
                || name.starts_with("starstream:token/"))
                && let WorldItem::Interface { id, .. } = item
            {
                abis.constructor_imports
                    .insert(name.clone(), types.signatures(*id, false)?);
            }
            if name.starts_with(EFFECT_INTERFACE_PREFIX)
                && let WorldItem::Interface { id, .. } = item
            {
                abis.unsupported_effects.extend(unsupported_effects(
                    &resolve,
                    &name,
                    *id,
                    AbiVariant::GuestImport,
                ));
                continue;
            }
            if name.starts_with(TYPED_UTXO_INTERFACE_PREFIX)
                || name.starts_with("starstream:token/")
            {
                // A missing id is reported if a constructor of it is imported.
                if let WorldItem::Interface {
                    external_id: Some(id),
                    ..
                } = item
                {
                    abis.resource_contracts
                        .insert(name.clone(), decode_contract_digest(id)?);
                }
                continue;
            }
            if name != SCRIPT_INTERFACE {
                continue;
            }
            let WorldItem::Interface { id, .. } = item else {
                return Err(error("script imports must be an interface"));
            };
            for (name, function) in &resolve.interfaces[*id].functions {
                let id = function
                    .external_id
                    .as_deref()
                    .ok_or_else(|| error(format!("script import {name} has no external-id")))?;
                let digest = decode_contract_digest(id)?;
                let script =
                    script_abi(&resolve, &mut types, &digest, function, ScriptSide::Import)?;
                abis.imports.insert(name.clone(), script);
            }
        }
        for (key, item) in &resolve.worlds[world].exports {
            let name = resolve.name_world_key(key);
            if let WorldItem::Interface { id, .. } = item {
                let interface = &resolve.interfaces[*id];
                if let Some(Type::Id(result)) = interface
                    .functions
                    .get("set-storage")
                    .and_then(|f| f.result)
                    && let TypeDefKind::Handle(wit_parser::Handle::Own(resource)) =
                        resolve.types[result].kind
                    && interface.types.get("token") == Some(&resource)
                {
                    abis.token_interfaces.insert(name.clone());
                }
                abis.constructor_exports
                    .insert(name.clone(), types.signatures(*id, true)?);
                if name.starts_with(EFFECT_HANDLER_INTERFACE_PREFIX) {
                    abis.unsupported_effects.extend(unsupported_effects(
                        &resolve,
                        &name,
                        *id,
                        AbiVariant::GuestExport,
                    ));
                }
            }
            if !exports.contains(&name.as_str()) {
                continue;
            }
            let WorldItem::Function(function) = item else {
                return Err(error(format!("script export {name} is not a function")));
            };
            let script = script_abi(
                &resolve,
                &mut types,
                contract_digest,
                function,
                ScriptSide::Export,
            )?;
            abis.exports.insert(name, script);
        }
        for name in exports {
            if !abis.exports.contains_key(*name) {
                return Err(error(format!(
                    "script export {name} has no component ABI metadata"
                )));
            }
        }
        Ok(abis)
    }
}

/// Reject a handle nested in a parameter or the result of any function `world` imports or exports,
/// except in a parameter of an imported effect, and a handle passed to a UTXO `main fn` or method
/// other than its receiver, or a handle returned by a UTXO or token method.
fn reject_nested_handles(resolve: &Resolve, world: WorldId) -> Result<(), TemplateBuildError> {
    let world = &resolve.worlds[world];
    for (imported, items) in [(true, &world.imports), (false, &world.exports)] {
        for (key, item) in items {
            let name = resolve.name_world_key(key);
            let effect = imported && name.starts_with(EFFECT_INTERFACE_PREFIX);
            let dynamic = name == DYNAMIC_UTXO_INTERFACE;
            let functions = match item {
                WorldItem::Interface { id, .. } => resolve.interfaces[*id]
                    .functions
                    .iter()
                    .map(|(function, ty)| (format!("{name}#{function}"), ty))
                    .collect(),
                WorldItem::Function(function) => vec![(name, function)],
                WorldItem::Type { .. } => continue,
            };
            for (name, function) in functions {
                let params = if effect {
                    &[][..]
                } else {
                    &function.params[..]
                };
                if params
                    .iter()
                    .map(|param| param.ty)
                    .chain(function.result)
                    .any(|ty| !is_handle(resolve, ty) && has_handles(resolve, ty))
                {
                    return Err(error(format!(
                        "{name} nests a handle in a parameter or its result, which proving templates do not bind"
                    )));
                }
                let method = dynamic || function.name.starts_with(METHOD_PREFIX);
                if (method || function.name.starts_with("[method]token."))
                    && function.result.is_some_and(|ty| has_handles(resolve, ty))
                {
                    return Err(error(format!(
                        "{name} returns a handle, which proving templates do not bind for UTXO or token method calls"
                    )));
                }
                let receivers = if method {
                    1
                } else if function.name.starts_with(CONSTRUCTOR_PREFIX) {
                    usize::from(!imported)
                } else {
                    continue;
                };
                if function
                    .params
                    .iter()
                    .skip(receivers)
                    .any(|param| has_handles(resolve, param.ty))
                {
                    return Err(error(format!(
                        "{name} takes a handle, which proving templates do not bind for UTXO calls"
                    )));
                }
            }
        }
    }
    Ok(())
}

fn unsupported_effects<'a>(
    resolve: &'a Resolve,
    name: &'a str,
    interface: InterfaceId,
    variant: AbiVariant,
) -> impl Iterator<Item = String> + 'a {
    resolve.interfaces[interface]
        .functions
        .iter()
        .filter(move |(.., function)| {
            let handler = matches!(variant, AbiVariant::GuestExport);
            let params = if handler { &function.params[..] } else { &[] };
            let signature = resolve.wasm_signature(variant, function);
            signature.retptr
                || (handler && signature.indirect_params)
                || params
                    .iter()
                    .map(|param| param.ty)
                    .chain(function.result)
                    .any(|ty| !by_value(resolve, ty))
        })
        .map(move |(function_name, ..)| format!("{name}#{function_name}"))
}

#[derive(Clone, Copy)]
enum ScriptSide {
    Import,
    Export,
}

/// Whether the canonical ABI represents `ty` by its flat values alone, with
/// nothing behind a pointer and no handle.
pub(super) fn by_value(resolve: &Resolve, ty: Type) -> bool {
    let all = |types: &mut dyn Iterator<Item = Type>| {
        for ty in types {
            if !by_value(resolve, ty) {
                return false;
            }
        }
        true
    };
    let Type::Id(id) = ty else {
        return !matches!(ty, Type::String | Type::ErrorContext);
    };
    match &resolve.types[id].kind {
        TypeDefKind::Type(inner) => by_value(resolve, *inner),
        TypeDefKind::Record(record) => all(&mut record.fields.iter().map(|field| field.ty)),
        TypeDefKind::Tuple(tuple) => all(&mut tuple.types.iter().copied()),
        TypeDefKind::Variant(variant) => all(&mut variant.cases.iter().filter_map(|case| case.ty)),
        TypeDefKind::Option(inner) => by_value(resolve, *inner),
        TypeDefKind::Result(result) => all(&mut [result.ok, result.err].into_iter().flatten()),
        TypeDefKind::Flags(_) | TypeDefKind::Enum(_) => true,
        _ => false,
    }
}

fn is_handle(resolve: &Resolve, mut ty: Type) -> bool {
    while let Type::Id(id) = ty {
        match resolve.types[id].kind {
            TypeDefKind::Type(inner) => ty = inner,
            TypeDefKind::Handle(_) => return true,
            _ => return false,
        }
    }
    false
}

fn has_handles(resolve: &Resolve, ty: Type) -> bool {
    let Type::Id(id) = ty else {
        return false;
    };
    let any = |types: &mut dyn Iterator<Item = Type>| {
        for ty in types {
            if has_handles(resolve, ty) {
                return true;
            }
        }
        false
    };
    match &resolve.types[id].kind {
        TypeDefKind::Handle(_) | TypeDefKind::Resource => true,
        TypeDefKind::Record(record) => any(&mut record.fields.iter().map(|field| field.ty)),
        TypeDefKind::Tuple(tuple) => any(&mut tuple.types.iter().copied()),
        TypeDefKind::Variant(variant) => any(&mut variant.cases.iter().filter_map(|case| case.ty)),
        TypeDefKind::Result(result) => any(&mut [result.ok, result.err].into_iter().flatten()),
        TypeDefKind::Map(key, value) => any(&mut [*key, *value].into_iter()),
        TypeDefKind::Future(inner) | TypeDefKind::Stream(inner) => any(&mut inner.iter().copied()),
        TypeDefKind::Type(inner)
        | TypeDefKind::Option(inner)
        | TypeDefKind::List(inner)
        | TypeDefKind::FixedLengthList(inner, ..) => has_handles(resolve, *inner),
        TypeDefKind::Flags(_) | TypeDefKind::Enum(_) | TypeDefKind::Unknown => false,
    }
}

fn require_scalar(resolve: &Resolve, mut ty: Type) -> Result<(), TemplateBuildError> {
    while let Type::Id(id) = ty {
        if let TypeDefKind::Type(inner) = resolve.types[id].kind {
            ty = inner;
        } else {
            return Err(error("expected a scalar coordinator parameter or result"));
        }
    }
    match ty {
        Type::Bool
        | Type::U8
        | Type::S8
        | Type::U16
        | Type::S16
        | Type::U32
        | Type::S32
        | Type::U64
        | Type::S64 => Ok(()),
        _ => Err(error("unsupported coordinator scalar type")),
    }
}

fn resource_handle_kind(resolve: &Resolve, mut ty: Type) -> Option<u8> {
    use wit_parser::{Handle, TypeOwner};
    let mut handle = false;
    while let Type::Id(id) = ty {
        let def = &resolve.types[id];
        match def.kind {
            TypeDefKind::Type(inner) => ty = inner,
            TypeDefKind::Handle(Handle::Own(id) | Handle::Borrow(id)) if !handle => {
                handle = true;
                ty = Type::Id(id);
            }
            TypeDefKind::Resource if handle => {
                let TypeOwner::Interface(owner) = def.owner else {
                    return None;
                };
                let interface = resolve.id_of(owner)?;
                let builtin = interface == "starstream:std/builtin";
                let local = interface.starts_with("starstream:self/");
                return match def.name.as_deref()? {
                    "utxo" if builtin || local || interface.starts_with("starstream:utxo/") => {
                        Some(1)
                    }
                    "token" if builtin || local || interface.starts_with("starstream:token/") => {
                        Some(2)
                    }
                    _ => None,
                };
            }
            _ => return None,
        }
    }
    None
}

fn script_abi(
    resolve: &Resolve,
    types: &mut crate::constructor_types::ConstructorTypes<'_>,
    digest: &[u8; 32],
    function: &Function,
    side: ScriptSide,
) -> Result<ScriptAbi, TemplateBuildError> {
    #[cfg(feature = "prover")]
    let resources = script_resource_slots(resolve, function, side)?;
    #[cfg(not(feature = "prover"))]
    script_resource_slots(resolve, function, side)?;
    let mut hash = Sha256::new();
    hash.update(b"starstream:coordinator:v1\0");
    hash.update(digest);
    hash.update((function.name.len() as u64).to_le_bytes());
    hash.update(function.name.as_bytes());
    hash.update((function.params.len() as u64).to_le_bytes());
    for param in &function.params {
        hash.update(types.digest(param.ty)?);
    }
    types.hash_optional_type(&mut hash, function.result)?;
    let digest = hash.finalize();
    let identity = ScriptIdentity(std::array::from_fn(|i| {
        u32::from_le_bytes(digest[4 * i..4 * i + 4].try_into().unwrap())
    }));
    Ok(ScriptAbi {
        identity,
        #[cfg(feature = "prover")]
        resources,
    })
}

/// Validate the call shape and locate each direct handle in the flattened Wasm parameters.
fn script_resource_slots(
    resolve: &Resolve,
    function: &Function,
    side: ScriptSide,
) -> Result<Vec<(usize, u8)>, TemplateBuildError> {
    if !function
        .params
        .iter()
        .any(|p| resource_handle_kind(resolve, p.ty).is_some())
    {
        let mut types = function
            .params
            .iter()
            .map(|param| param.ty)
            .chain(function.result);
        match side {
            ScriptSide::Import => {
                if function.params.len() > Resolve::MAX_FLAT_PARAMS {
                    return Err(error(
                        "coordinator calls with indirect canonical ABI arguments are deferred (maximum 16 scalar parameters)",
                    ));
                }
                for ty in types {
                    require_scalar(resolve, ty)?;
                }
            }
            ScriptSide::Export => {
                let signature = resolve.wasm_signature(AbiVariant::GuestExport, function);
                if signature.indirect_params
                    || signature.retptr
                    || !types.all(|ty| is_handle(resolve, ty) || by_value(resolve, ty))
                {
                    return Err(error(format!(
                        "script export {} passes arguments or its result through memory, which entry events do not commit to yet",
                        function.name
                    )));
                }
            }
        }
        return Ok(Vec::new());
    }
    let mut buffer = [WasmType::I32; Resolve::MAX_FLAT_PARAMS];
    let mut flat = FlatTypes::new(&mut buffer);
    let mut resources = Vec::new();
    for param in &function.params {
        if let Some(kind) = resource_handle_kind(resolve, param.ty) {
            if resources.len() == 4 {
                return Err(error(
                    "coordinator calls support at most four resource arguments",
                ));
            }
            resources.push((flat.to_vec().len(), kind));
        } else if !by_value(resolve, param.ty) {
            return Err(error(
                "resource calls require direct arguments without nested handles",
            ));
        }
        if !resolve.push_flat(&param.ty, &mut flat) {
            return Err(error(
                "resource call arguments must fit the direct canonical ABI",
            ));
        }
    }
    if let Some(result) = function.result {
        require_scalar(resolve, result)?;
    }
    Ok(resources)
}

/// Identity committed by `NewUtxo` and by the constructor's `EnterConstructor`.
///
/// `utxo` is the UTXO's interface name and `constructor` its name without the
/// `[static]utxo.` prefix, both as exported by the contract with `contract_digest`.
pub(crate) fn hash_constructor(
    contract_digest: &[u8; 32],
    utxo: &str,
    constructor: &str,
    params: &[wasmparser::ValType],
    signature: Option<[u8; 32]>,
) -> Result<ConstructorIdentity, TemplateBuildError> {
    let mut hash = Sha256::new();
    hash.update(b"starstream:constructor\0");
    hash.update(contract_digest);
    for name in [utxo, constructor] {
        hash.update((name.len() as u64).to_le_bytes());
        hash.update(name.as_bytes());
    }
    hash.update((params.len() as u64).to_le_bytes());
    let mut encoded_params = Vec::with_capacity(params.len());
    for ty in params {
        let ty = match ty {
            wasmparser::ValType::I32 => wasm_encoder::ValType::I32,
            wasmparser::ValType::I64 => wasm_encoder::ValType::I64,
            _ => return Err(error(format!("unsupported constructor parameter {ty}"))),
        };
        ty.encode(&mut encoded_params);
    }
    hash.update(encoded_params);
    if let Some(signature) = signature {
        hash.update(signature);
    }
    let digest = hash.finalize();
    Ok(ConstructorIdentity(std::array::from_fn(|i| {
        u32::from_le_bytes(digest[i * 4..i * 4 + 4].try_into().unwrap())
    })))
}

/// Identity of the UTXO or token type exported as `resource` by the contract
/// with `contract_digest`, as the runtime's type tests compare it.
pub fn type_identity(contract_digest: &[u8; 32], resource: &str) -> TypeIdentity {
    let mut hash = Sha256::new();
    hash.update(b"starstream:type\0");
    hash.update(contract_digest);
    hash.update(
        u64::try_from(resource.len())
            .unwrap_or(u64::MAX)
            .to_le_bytes(),
    );
    hash.update(resource.as_bytes());
    let digest = hash.finalize();
    TypeIdentity(array::from_fn(|i| {
        u32::from_le_bytes(digest[i * 4..i * 4 + 4].try_into().unwrap())
    }))
}

/// Identity committed by the entry event of a coordination script.
pub fn coordination_script_identity(
    wasm: &[u8],
    digest: &[u8; 32],
    name: &str,
) -> Result<ScriptIdentity, TemplateBuildError> {
    Ok(CoordinatorAbis::decode(wasm, &[name], digest)?.exports[name].identity)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn script(id: &str, declaration: &str) -> ScriptIdentity {
        try_script(id, declaration, ScriptSide::Import).unwrap()
    }

    fn try_script(
        id: &str,
        declaration: &str,
        side: ScriptSide,
    ) -> Result<ScriptIdentity, TemplateBuildError> {
        script_for_digest(&Sha256::digest(id.as_bytes()).into(), declaration, side)
    }

    fn script_for_digest(
        digest: &[u8; 32],
        declaration: &str,
        side: ScriptSide,
    ) -> Result<ScriptIdentity, TemplateBuildError> {
        let mut resolve = Resolve::default();
        let package = resolve
            .push_str(
                "test.wit",
                &format!("package test:coord; world root {{ {declaration} }}"),
            )
            .unwrap();
        let world = resolve.packages[package].worlds["root"];
        let function = resolve.worlds[world]
            .exports
            .values()
            .find_map(|item| match item {
                WorldItem::Function(function) => Some(function),
                _ => None,
            })
            .unwrap();
        let mut types = crate::constructor_types::ConstructorTypes::new(&resolve, world, digest);
        Ok(script_abi(&resolve, &mut types, digest, function, side)?.identity)
    }

    #[test]
    fn typed_utxo_script_import_matches_its_defining_contract_export() {
        fn decode_world(
            imports: &[&str],
            world: &str,
            digest: &[u8; 32],
            exports: &[&str],
        ) -> CoordinatorAbis {
            let mut resolve = Resolve::default();
            for package in imports {
                resolve.push_str("dependency.wit", package).unwrap();
            }
            let package = resolve.push_str("world.wit", world).unwrap();
            let world = resolve.packages[package].worlds["root"];
            let mut wasm = wasm_encoder::Module::new().finish();
            wit_component::embed_component_metadata(
                &mut wasm,
                &resolve,
                world,
                wit_component::StringEncoding::UTF8,
                false,
            )
            .unwrap();
            CoordinatorAbis::decode(&wasm, exports, digest).unwrap()
        }

        let owner = [0x11; 32];
        let owner_id = starstream_types::encode_digest(&owner);
        let callee = decode_world(
            &["package starstream:self; interface coin { resource utxo; }"],
            "package fixture:callee; world root {
                import starstream:self/coin;
                use starstream:self/coin.{utxo};
                export spend: func(coin: utxo);
            }",
            &owner,
            &["spend"],
        );
        let scripts = format!(
            r#"package starstream:contract; interface scripts {{
            use starstream:utxo/coin.{{utxo}};
            @external-id("{owner_id}") spend: func(coin: utxo);
        }}"#
        );
        let caller = |resource_owner: &str| {
            let world = format!(
                r#"package fixture:caller; world root {{
                @external-id("{resource_owner}") import starstream:utxo/coin;
                import starstream:contract/scripts;
            }}"#
            );
            decode_world(
                &[
                    "package starstream:utxo; interface coin { resource utxo; }",
                    &scripts,
                ],
                &world,
                &[0x22; 32],
                &[],
            )
        };
        let exported = &callee.exports["spend"];
        let imported = &caller(&owner_id).imports["spend"];
        #[cfg(feature = "prover")]
        assert_eq!(exported.resources, [(0, 1)]);
        #[cfg(feature = "prover")]
        assert_eq!(imported.resources, exported.resources);
        assert_eq!(imported.identity, exported.identity);
        assert_ne!(
            caller(&starstream_types::encode_digest(&[0x33; 32])).imports["spend"].identity,
            exported.identity
        );
    }

    #[test]
    fn decodes_only_canonical_contract_digests() {
        use starstream_types::encode_digest;

        let digest = [0xab; 32];
        assert_eq!(
            decode_contract_digest(&encode_digest(&digest)).unwrap(),
            digest
        );
        let hash = multihash::Multihash::<32>::wrap(0x12, &digest).unwrap();
        for id in [
            "ab".repeat(32),
            multibase::encode(multibase::Base::Base32Upper, hash.to_bytes()),
            multibase::encode(multibase::Base::Base58Btc, hash.to_bytes()),
        ] {
            assert!(decode_contract_digest(&id).is_err());
        }
    }

    #[test]
    fn rejects_invalid_contract_digests() {
        for id in ["", "contract-a", &"ab".repeat(31), &"gg".repeat(32)] {
            assert!(decode_contract_digest(id).is_err());
        }
        for (code, bytes) in [
            (0x13, vec![0; 32]),
            (0x12, vec![0; 31]),
            (0x12, vec![0; 33]),
        ] {
            let hash = multihash::Multihash::<64>::wrap(code, &bytes).unwrap();
            let id = multibase::encode(multibase::Base::Base32Lower, hash.to_bytes());
            assert!(decode_contract_digest(&id).is_err());
        }
    }

    #[test]
    fn scalar_identity_rejects_aggregates_and_user_defined_resources() {
        for declaration in [
            "record pair { a: s64, b: s64 } export foo: func(x: pair);",
            "resource r; export foo: func(x: borrow<r>);",
            "export foo: func(x: option<u8>) -> s64;",
        ] {
            // An importer cannot name the script...
            assert!(try_script("contract-a", declaration, ScriptSide::Import).is_err());
            // ...but it still has an identity as a transaction's entry, which
            // no scalar signature can collide with.
            let entry = try_script("contract-a", declaration, ScriptSide::Export).unwrap();
            assert_ne!(entry, script("contract-a", "export foo: func(x: s64);"));
            assert_ne!(entry, script("contract-a", "export foo: func() -> s64;"));
            assert_ne!(
                entry,
                script("contract-a", "export foo: func(x: s64) -> s64;")
            );
        }
        // Anything passed through memory would be committed by address only.
        let wide = (0..17).map(|i| format!("p{i}: s64")).collect::<Vec<_>>();
        for declaration in [
            "export foo: func() -> list<u8>;",
            "export foo: func(x: string) -> s64;",
            "record bytes { data: list<u8> } export foo: func(x: bytes);",
            "export foo: func(x: option<string>);",
            "export foo: func() -> tuple<s64, s64>;",
            &format!("export foo: func({});", wide.join(", ")),
        ] {
            let Err(TemplateBuildError::CoordinatorAbi { message }) =
                try_script("contract-a", declaration, ScriptSide::Export)
            else {
                panic!("passing values through memory must be rejected");
            };
            assert!(message.contains("through memory"), "{message}");
        }
        // A scalar signature has the same identity on both sides.
        let declaration = "export foo: func(x: s64) -> s64;";
        assert_eq!(
            try_script("contract-a", declaration, ScriptSide::Export).unwrap(),
            script("contract-a", declaration)
        );
    }

    #[test]
    fn rejects_handles_passed_to_utxo_calls() {
        let check = |interface: &str| {
            let mut resolve = Resolve::default();
            let package = resolve
                .push_str(
                    "test.wit",
                    &format!(
                        "package test:coord; world root {{ import i: interface {{ {interface} }} }}"
                    ),
                )
                .unwrap();
            reject_nested_handles(&resolve, resolve.packages[package].worlds["root"])
        };
        for interface in [
            "resource token; resource utxo { start: static func(t: token) -> utxo; }",
            "resource token; resource utxo { take: func(t: token); }",
        ] {
            let Err(TemplateBuildError::CoordinatorAbi { message }) = check(interface) else {
                panic!("a handle argument must be rejected");
            };
            assert!(message.contains("takes a handle"), "{message}");
        }
        for interface in [
            "resource token; resource utxo { give: func() -> token; }",
            "resource token { split: func() -> token; }",
        ] {
            let Err(TemplateBuildError::CoordinatorAbi { message }) = check(interface) else {
                panic!("a handle result must be rejected");
            };
            assert!(message.contains("returns a handle"), "{message}");
        }
        check("resource utxo { start: static func(x: s64) -> utxo; take: func(x: s64); }").unwrap();
    }

    #[test]
    fn rejects_nested_handles() {
        let check = |world: &str| {
            let mut resolve = Resolve::default();
            let package = resolve
                .push_str(
                    "test.wit",
                    &format!(
                        "package test:coord; package starstream:effects {{ interface e {{ resource utxo; raise: func(x: option<utxo>); }} interface f {{ resource utxo; raise: func() -> option<utxo>; }} }} world root {{ {world} }}"
                    ),
                )
                .unwrap();
            reject_nested_handles(&resolve, resolve.packages[package].worlds["root"])
        };
        for world in [
            "resource r; export foo: func(x: option<borrow<r>>);",
            "resource r; export foo: func(x: tuple<s64, r>);",
            "import i: interface { resource utxo; emit: func(x: option<utxo>); }",
            "import starstream:effects/f;",
        ] {
            let Err(TemplateBuildError::CoordinatorAbi { message }) = check(world) else {
                panic!("a nested handle must be rejected");
            };
            assert!(message.contains("nests a handle"), "{message}");
        }
        for world in [
            "resource r; export foo: func() -> r;",
            "import starstream:effects/e;",
        ] {
            check(world).unwrap();
        }
    }

    #[test]
    fn identity_binds_structural_parameter_and_result_types() {
        let entry =
            |declaration| try_script("contract-a", declaration, ScriptSide::Export).unwrap();
        let base = entry("record pair { a: s64, b: u64 } export foo: func(x: pair) -> tuple<u32>;");
        assert_ne!(
            base,
            entry("record pair { a: u64, b: s64 } export foo: func(x: pair) -> tuple<u32>;")
        );
        assert_ne!(
            base,
            entry("record pair { a: s64, b: u64 } export foo: func(x: pair) -> tuple<s32>;")
        );
    }

    #[test]
    fn identity_binds_contract_export_and_scalar_signature() {
        let base = script("contract-a", "export foo: func(x: s64) -> s64;");
        assert_ne!(
            base,
            script("contract-b", "export foo: func(x: s64) -> s64;")
        );
        assert_ne!(
            base,
            script("contract-a", "export bar: func(x: s64) -> s64;")
        );
        assert_ne!(
            base,
            script("contract-a", "export foo: func(x: u64) -> s64;")
        );
        assert_ne!(
            base,
            script("contract-a", "export foo: func(x: s64) -> u64;")
        );
        assert_eq!(
            base,
            script("contract-a", "export foo: func(renamed: s64) -> s64;")
        );
    }
}
