//! Resolve ABI declarations and implementation signatures during static analysis.

use crate::annotations::Annotated;
use crate::artifact::AsResult;
use crate::names::IdentifierText;
use crate::validate::SupportsResult;
use k::builtin::{Bool, List, Map, Set, list, map, set};
use starstream_syntax::{SourceDeclarations, SourceIdentifier, SourceProgram};
use starstream_syntax::abi::{
    AbiDeclaration, AbiImplementation, AbiImplementations, AbiSignature, AbiSignatures,
    Implementation, ImplementationList, Signature, SignatureList,
};
use starstream_syntax::utxo::{Member, UtxoMemberList, UtxoMembers};
use starstream_typed_ast::abi::{AbiMethod, TypedAbiMethod};
use starstream_typed_ast::value_type::{AggregateType, ValueType};

#[k::function(total, internal)]
pub fn CollectAbis(
    source: k::Term<SourceProgram>,
    abis: k::Term<Map<SourceIdentifier, AbiSignatures>>,
) -> k::Term<Map<SourceIdentifier, AbiSignatures>>;

k::equations! {
    for CollectAbis;
    collect_sequence: (SourceDeclarations::More(head, tail), abis) =>
        CollectAbis(tail, CollectAbis(head, abis));
    collect_abi: (AbiDeclaration::Declare(name, signatures), abis) => map::update(abis, name, signatures);
    #[k::equation(owise)]
    unrelated_declaration: (_, abis) => abis;
}

#[k::function(total, internal)]
pub fn ImplementedAbis(
    members: k::Term<UtxoMembers>,
    abis: k::Term<Set<SourceIdentifier>>,
) -> k::Term<Set<SourceIdentifier>>;

k::equations! {
    for ImplementedAbis;
    scan_members: (UtxoMemberList::More(head, tail), abis) =>
        ImplementedAbis(tail, ImplementedAbis(head, abis));
    implemented_abi: (Member::AbiImpl(abi, _), abis) => set::union(abis, set::item(abi));
    #[k::equation(owise)]
    unrelated_member: (_, abis) => abis;
}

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
pub fn TypedAbiMethods(
    signatures: k::Term<AbiSignatures>,
) -> k::Term<List<TypedAbiMethod>>;

#[k::function(partial, internal)]
pub fn TypedAbiSignature(signature: k::Term<AbiSignature>) -> k::Term<TypedAbiMethod>;

k::equations! {
    for TypedAbiMethods;
    next_signature: (SignatureList::More(first, rest)) =>
        list::concat(list::item(TypedAbiSignature(first)), TypedAbiMethods(rest));
}

#[k::equation]
fn last_typed_abi_signature(
    signature: AbiSignature,
    k::term![TypedAbiMethods(signature)]: k::Term<List<TypedAbiMethod>>,
) -> k::Term<List<TypedAbiMethod>> {
    list::item(TypedAbiSignature(signature))
}

k::equations! {
    for TypedAbiSignature;
    unit_method: (Signature::Unit(name)) =>
        AbiMethod::Method(IdentifierText(name), [], AsResult(AggregateType::Unit()));
    #[k::requires(SupportsResult(Annotated(result)))]
    method_with_result: (Signature::Value(name, result)) =>
        AbiMethod::Method(IdentifierText(name), [], AsResult(Annotated(result)));
}

#[k::function(total, internal)]
pub fn SupportsAbiSignatures(signatures: k::Term<AbiSignatures>) -> k::Term<Bool>;

k::equations! {
    for SupportsAbiSignatures;
    next_signature: (SignatureList::More(head, rest)) =>
        SupportsAbiSignatures(head) && SupportsAbiSignatures(rest);
    unit_signature: (Signature::Unit(_)) => true;
    value_signature: (Signature::Value(_, result)) => SupportsResult(Annotated(result));
}
