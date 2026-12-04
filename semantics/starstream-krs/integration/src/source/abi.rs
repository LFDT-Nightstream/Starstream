//! Collect ABI declarations and check resource method signatures.

use super::utxo::{ElaborateMethod, Functions, JoinMembers, MethodEntry, ResourceEntries};
use super::{Annotated, IdentifierText};
use crate::image::{AggregateType, Capabilities, Capability, Instruction, ValueType};
use crate::source::elaborate::{Binding, BindingName, ResolvedCode};
use k::builtin::{Map, Set, kequal, map, set, string};
use starstream_syntax::SourceIdentifier;
use starstream_syntax::abi::{
    AbiImplementations, AbiSignatures, Implementation, ImplementationList,
    Signature, SignatureList,
};
use starstream_syntax::utxo::{Member, UtxoMemberList, UtxoMembers};

pub use starstream_typecheck::abi::CollectAbis;

#[k::function(total, internal)]
pub fn ImplementedAbiNames(members: k::Term<UtxoMembers>) -> k::Term<Set<string::String>>;

k::equations! {
    for ImplementedAbiNames;
    remaining_members: (UtxoMemberList::More(head, rest)) =>
        set::union(ImplementedAbiNames(head), ImplementedAbiNames(rest));
    implemented_abi: (Member::AbiImpl(name, _)) => set::item(IdentifierText(name));
    implemented_empty_abi: (Member::AbiImplEmpty(name)) => set::item(IdentifierText(name));
    #[k::equation(owise)]
    member_without_implementation: (_) => set::empty();
}

// The legacy image accepts nullary ABI methods and compares their declared result types.
#[k::function(partial, internal)]
pub fn DeclareSignatures(
    methods: k::Term<AbiSignatures>,
    signatures: k::Term<Map<SourceIdentifier, ValueType>>,
) -> k::Term<Map<SourceIdentifier, ValueType>>;

k::equations! {
    for DeclareSignatures;
    more_signatures: (SignatureList::More(head, tail), seen) =>
        DeclareSignatures(tail, DeclareSignatures(head, seen));
    unit_signature: (Signature::Unit(name), seen) => map::update(seen, name, AggregateType::Unit());
    value_signature: (Signature::Value(name, ty), seen) => map::update(seen, name, Annotated(ty));
}

#[k::function(partial, internal)]
pub fn ImplementationSignatures(
    methods: k::Term<AbiImplementations>,
    signatures: k::Term<Map<SourceIdentifier, ValueType>>,
) -> k::Term<Map<SourceIdentifier, ValueType>>;

k::equations! {
    for ImplementationSignatures;
    more_implementation_signatures: (ImplementationList::More(head, tail), seen) =>
        ImplementationSignatures(tail, ImplementationSignatures(head, seen));
    unit_implementation: (Implementation::UnitBody(name, _), seen) =>
        map::update(seen, name, AggregateType::Unit());
    empty_implementation: (Implementation::EmptyBody(name), seen) =>
        map::update(seen, name, AggregateType::Unit());
    value_implementation: (Implementation::ValueBody(name, ty, _), seen) =>
        map::update(seen, name, Annotated(ty));
}

#[k::function(partial, internal)]
pub fn ElaborateImplementation(
    declared: k::Term<AbiSignatures>,
    methods: k::Term<AbiImplementations>,
    bindings: k::Term<Map<BindingName, Binding>>,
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
    bindings: k::Term<Map<BindingName, Binding>>,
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
