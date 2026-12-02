//! Collect ABI declarations and check resource method signatures.

use super::utxo::{ElaborateMethod, Functions, JoinMembers, MethodEntry, ResourceEntries};
use super::{Annotated, IdentifierText, SourceIdentifier};
use crate::image::{AggregateType, Capabilities, Capability, Instruction, ValueType};
use crate::source::elaborate::{Binding, ResolvedCode};
use k::builtin::{Map, kequal, map};
use starstream_syntax::abi::{
    AbiImplementations, AbiSignatures, Implementation, ImplementationList,
    Signature, SignatureList,
};

pub use starstream_typecheck::abi::{
    CollectAbis, DeclareSignatures, ImplementationSignatures, ImplementedAbis,
};

#[k::function(partial, internal)]
pub fn ElaborateImplementation(
    declared: k::Term<AbiSignatures>,
    methods: k::Term<AbiImplementations>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<ResourceEntries> {
    if kequal::eq(
        DeclareSignatures(declared, map::empty()),
        ImplementationSignatures(methods, map::empty()),
    ) {
        ElaborateAbiBodies(methods, bindings)
    } else {
        Functions::Invalid("abi-implementation-signature")
    }
}

#[k::function(partial, internal)]
pub fn ElaborateAbiBodies(
    methods: k::Term<AbiImplementations>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<ResourceEntries>;

k::equations! {
    for ElaborateAbiBodies;
    more_abi_methods: (ImplementationList::More(head, tail), bindings) =>
        JoinMembers(ElaborateAbiBodies(head, bindings), ElaborateAbiBodies(tail, bindings));
    unit_abi_method: (Implementation::UnitBody(name, body), bindings) =>
        MethodEntry(name, ElaborateMethod(body, AggregateType::Unit(), bindings));
    empty_abi_method: (Implementation::EmptyBody(name), _) =>
        MethodEntry(name, ResolvedCode::Code(Instruction::ReturnUnit()));
    value_abi_method: (Implementation::ValueBody(name, ty, body), bindings) =>
        MethodEntry(name, ElaborateMethod(body, Annotated(ty), bindings));
}

#[k::function(partial, internal)]
pub fn AbiCapabilities(
    signatures: k::Term<AbiSignatures>,
    next: k::Term<Capabilities>,
) -> k::Term<Capabilities>;

k::equations! {
    for AbiCapabilities;
    more_capabilities: (SignatureList::More(head, tail), next) =>
        AbiCapabilities(head, AbiCapabilities(tail, next));
    unit_capability: (Signature::Unit(name), next) => Capability::Method(IdentifierText(name), next);
    value_capability: (Signature::Value(name, _), next) => Capability::Method(IdentifierText(name), next);
}
