//! Resolve ABI declarations and implementation signatures during static analysis.

use crate::annotations::{AnnotationResolution, ResolvedAnnotation, ScopedAnnotation};
use crate::artifact::AsResult;
use crate::effects::{EffectParameters, EffectResult, SupportsEffectResult};
use crate::names::IdentifierText;
use crate::invoke::FindBinding;
use crate::parameters::{
    CheckParameters, CheckScopedParameters, CheckResourceParameters, CheckedParameters, ParameterCheck,
};
use crate::validate::SupportsResult;
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Pending, Plan, Qualified, Read};
use crate::types::{Expected, Progress, Solution, Solved, TypeRef, Types, Walk};
use k::builtin::{Bool, Int, List, Map, Set, list, map, set, string};
use starstream_syntax::abi::{
    AbiDeclaration, AbiSignature, AbiSignatures, Signature, SignatureList,
};
use starstream_syntax::utxo::{Member, UtxoMemberList, UtxoMembers};
use starstream_syntax::{SourceDeclarations, SourceIdentifier, SourceProgram};
use starstream_typed_ast::abi::{AbiMethod, TypedAbiMethod};
use starstream_typed_ast::CheckedResult;
use starstream_typed_ast::call::DeclarationId;
use starstream_typed_ast::value_type::AggregateType;

#[k::function(total, internal)]
pub fn RegisterAbi(
    methods: k::Term<List<TypedAbiMethod>>, declaration: k::Term<DeclarationId>,
    name: k::Term<string::String>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Map<BindingName, Binding>> {
    let entry = BoundName::Bound(BindingPlace::AbiDeclaration(methods),
        Expected::Fixed(AggregateType::Abi(declaration)), false);
    map::update(map::update(scope, Qualified::Abi(name), entry),
        Qualified::AbiIdentity(declaration), entry)
}

#[k::function(partial, internal)]
pub fn ProbeAbi(
    name: k::Term<SourceIdentifier>, abi: k::Term<SourceIdentifier>,
    scope: k::Term<Map<BindingName, Binding>>, site: k::Term<Int>,
) -> k::Term<Plan> {
    PlanAbiProbe(FindBinding(scope, IdentifierText(name)), FindBinding(scope, Qualified::Abi(IdentifierText(abi))),
        Expected::Inferred(site))
}

#[k::function(partial, internal)]
pub fn PlanAbiProbe(receiver: k::Term<Binding>, abi: k::Term<Binding>, ty: k::Term<TypeRef>) -> k::Term<Plan>;

k::equations! {
    for PlanAbiProbe;
    unknown_probe_receiver: (BoundName::Missing(), _, _) => Pending::Error("unbound-name");
    unknown_probed_abi: (receiver @ BoundName::Bound(_, _, _), BoundName::Missing(), ty) =>
        Pending::UnresolvedAbiProbe(Read(receiver, ty), ty);
    known_abi_probe: (receiver @ BoundName::Bound(_, _, _), BoundName::Bound(BindingPlace::AbiDeclaration(methods), _, _), ty) =>
        Pending::AbiProbe(Read(receiver, ty), ty, AbiMethodNames(methods, 0));
}

#[k::function(partial, internal)]
pub fn NarrowAbiScope(
    name: k::Term<SourceIdentifier>, abi: k::Term<SourceIdentifier>, scope: k::Term<Map<BindingName, Binding>>, site: k::Term<Int>,
) -> k::Term<Map<BindingName, Binding>> {
    NarrowAbiBinding(IdentifierText(name), FindBinding(scope, IdentifierText(name)),
        FindBinding(scope, Qualified::Abi(IdentifierText(abi))), scope, site)
}

#[k::function(total, internal)]
pub fn NarrowAbiBinding(
    name: k::Term<string::String>, receiver: k::Term<Binding>, abi: k::Term<Binding>,
    scope: k::Term<Map<BindingName, Binding>>, site: k::Term<Int>,
) -> k::Term<Map<BindingName, Binding>>;

k::equations! {
    for NarrowAbiBinding;
    narrowed_binding: (name, BoundName::Bound(place, ty, _),
        BoundName::Bound(BindingPlace::AbiDeclaration(_), abi_type, _), scope, site) =>
        map::update(scope, name, BoundName::Bound(BindingPlace::AbiView(place, ty, site), abi_type, false));
    #[k::equation(owise)]
    unresolved_narrowing: (_, _, _, scope, _) => scope;
}

#[k::function(partial, internal)]
pub fn AbiMethodNames(methods: k::Term<List<TypedAbiMethod>>, index: k::Term<Int>) -> k::Term<List<string::String>>;

#[k::function(total, internal)]
pub fn AbiMethodName(method: k::Term<TypedAbiMethod>) -> k::Term<string::String>;

k::equations! {
    for AbiMethodNames;
    #[k::requires(index < list::size(methods))]
    next_abi_method_name: (methods, index) =>
        list::concat(list::item(AbiMethodName(list::get(methods, index))), AbiMethodNames(methods, index + 1));
    #[k::requires(index == list::size(methods))]
    all_abi_method_names: (methods, index) => [];
}

k::equations! {
    for AbiMethodName;
    abi_name: (AbiMethod::Method(name, _, _)) => name;
}

#[k::function(total, internal)]
pub fn CollectAbis(
    source: k::Term<SourceProgram>,
    abis: k::Term<Map<string::String, AbiSignatures>>,
) -> k::Term<Map<string::String, AbiSignatures>>;

k::equations! {
    for CollectAbis;
    collect_sequence: (SourceDeclarations::More(head, tail), abis) =>
        CollectAbis(tail, CollectAbis(head, abis));
    collect_abi: (AbiDeclaration::Declare(name, signatures), abis) => map::update(abis, IdentifierText(name), signatures);
    #[k::equation(owise)]
    unrelated_declaration: (_, abis) => abis;
}

#[k::function(partial, internal)]
pub fn ImplementedAbis(
    members: k::Term<UtxoMembers>,
    scope: k::Term<Map<BindingName, Binding>>,
    abis: k::Term<Set<DeclarationId>>,
) -> k::Term<Set<DeclarationId>>;

#[k::function(total)]
fn AddImplementedAbi(binding: k::Term<Binding>, abis: k::Term<Set<DeclarationId>>) -> k::Term<Set<DeclarationId>>;

k::equations! {
    for ImplementedAbis;
    scan_members: (UtxoMemberList::More(head, tail), scope, abis) =>
        ImplementedAbis(tail, scope, ImplementedAbis(head, scope, abis));
    implemented_abi: (Member::AbiImpl(abi, _), scope, abis) =>
        AddImplementedAbi(FindBinding(scope, Qualified::Abi(IdentifierText(abi))), abis);
    empty_implemented_abi: (Member::AbiImplEmpty(abi), scope, abis) =>
        AddImplementedAbi(FindBinding(scope, Qualified::Abi(IdentifierText(abi))), abis);
    #[k::equation(owise)]
    unrelated_member: (_, _, abis) => abis;
}

k::equations! {
    for AddImplementedAbi;
    resolved_implementation: (BoundName::Bound(BindingPlace::AbiDeclaration(_), Expected::Fixed(AggregateType::Abi(abi)), _), abis) =>
        set::union(abis, set::item(abi));
    #[k::equation(owise)]
    unknown_implementation: (_, abis) => abis;
}

#[k::function(partial, internal)]
pub fn AbiMethodTable(
    methods: k::Term<List<TypedAbiMethod>>,
    index: k::Term<Int>,
    table: k::Term<Map<string::String, TypedAbiMethod>>,
) -> k::Term<Map<string::String, TypedAbiMethod>>;

k::equations! {
    for AbiMethodTable;
    #[k::requires(index < list::size(methods))]
    next_method: (methods, index, table) =>
        AbiMethodTable(methods, index + 1,
            map::update(table, AbiMethodName(list::get(methods, index)), list::get(methods, index)));
    #[k::requires(index == list::size(methods))]
    all_methods: (methods, index, table) => table;
}

k::sorts! { CheckedAbiSignatures; }

#[k::constructors(sort = CheckedAbiSignatures, result = k::KResult, internal)]
pub enum AbiCheck {
    #[k::syntax("#checkedAbiSignatures({methods})")]
    Ready { methods: List<TypedAbiMethod> },
    #[k::syntax("#rejectedAbiSignature({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedAbiSignature")]
    Unsupported(),
}

#[k::function(partial, internal)]
pub fn CheckAbiSignatures(signatures: k::Term<AbiSignatures>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<CheckedAbiSignatures>;

#[k::function(partial)]
fn CheckAbiSignature(signature: k::Term<AbiSignature>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<CheckedAbiSignatures>;

#[k::function(total)]
fn JoinAbiMethods(first: k::Term<CheckedAbiSignatures>, rest: k::Term<CheckedAbiSignatures>) -> k::Term<CheckedAbiSignatures>;

k::equations! {
    for CheckAbiSignatures;
    next_signature: (SignatureList::More(first, rest), scope) =>
        JoinAbiMethods(CheckAbiSignature(first, scope), CheckAbiSignatures(rest, scope));
}

#[k::equation]
fn last_checked_signature(
    signature: AbiSignature, scope: Map,
    k::term![CheckAbiSignatures(signature, scope)]: k::Term<CheckedAbiSignatures>,
) -> k::Term<CheckedAbiSignatures> {
    CheckAbiSignature(signature, scope)
}

k::equations! {
    for JoinAbiMethods;
    preceding_signature_rejected: (AbiCheck::Rejected(reason), _) => AbiCheck::Rejected(reason);
    preceding_signature_unsupported: (AbiCheck::Unsupported(), _) => AbiCheck::Unsupported();
    joined_methods: (AbiCheck::Ready(first), AbiCheck::Ready(rest)) => AbiCheck::Ready(list::concat(first, rest));
    #[k::equation(owise)]
    following_signature: (AbiCheck::Ready(_), rest) => rest;
}

#[k::function(partial)]
fn ResolveAbiMethodSignature(
    name: k::Term<string::String>, result: k::Term<AnnotationResolution>, parameters: k::Term<CheckedParameters>,
) -> k::Term<CheckedAbiSignatures>;

k::equations! {
    for ResolveAbiMethodSignature;
    rejected_result: (_, ResolvedAnnotation::Rejected(reason), _) => AbiCheck::Rejected(reason);
    unresolved_result: (_, ResolvedAnnotation::Unsupported(), _) => AbiCheck::Unsupported();
    #[k::requires(!SupportsResult(result))]
    unsupported_result: (_, ResolvedAnnotation::Known(result), _) => AbiCheck::Unsupported();
    #[k::requires(SupportsResult(result))]
    rejected_parameter: (_, ResolvedAnnotation::Known(result), ParameterCheck::Rejected(reason)) => AbiCheck::Rejected(reason);
    #[k::requires(SupportsResult(result))]
    unsupported_parameter: (_, ResolvedAnnotation::Known(result), ParameterCheck::Unsupported()) => AbiCheck::Unsupported();
    #[k::requires(SupportsResult(result))]
    publish_method: (name, ResolvedAnnotation::Known(result), ParameterCheck::Ready(params, _)) =>
        AbiCheck::Ready(list::item(AbiMethod::Method(name, params, AsResult(result))));
}

#[k::function(total)]
fn CheckAbiEventParameters(parameters: k::Term<CheckedParameters>) -> k::Term<CheckedAbiSignatures>;

k::equations! {
    for CheckAbiEventParameters;
    valid_parameters: (ParameterCheck::Ready(_, _)) => AbiCheck::Ready([]);
    invalid_parameters: (ParameterCheck::Rejected(reason)) => AbiCheck::Rejected(reason);
    unsupported_parameters: (ParameterCheck::Unsupported()) => AbiCheck::Unsupported();
}

#[k::function(total)]
fn CheckAbiEffectResult(valid: k::Term<Bool>) -> k::Term<CheckedAbiSignatures> {
    if valid { AbiCheck::Ready([]) } else { AbiCheck::Unsupported() }
}

k::equations! {
    for CheckAbiSignature;
    unit_method: (Signature::Unit(name), _) =>
        AbiCheck::Ready(list::item(AbiMethod::Method(IdentifierText(name), [], AsResult(AggregateType::Unit()))));
    value_method: (Signature::Value(name, result), scope) =>
        ResolveAbiMethodSignature(IdentifierText(name), ScopedAnnotation(result, scope), ParameterCheck::Ready([], map::empty()));
    unit_parameterized_method: (Signature::UnitWithParameters(name, params), scope) =>
        ResolveAbiMethodSignature(IdentifierText(name), ResolvedAnnotation::Known(AggregateType::Unit()),
            CheckScopedParameters(params, scope, ParameterCheck::Ready([], map::empty())));
    value_parameterized_method: (Signature::ValueWithParameters(name, params, result), scope) =>
        ResolveAbiMethodSignature(IdentifierText(name), ScopedAnnotation(result, scope),
            CheckScopedParameters(params, scope, ParameterCheck::Ready([], map::empty())));
    event_signature: (Signature::Event(_, params), _) =>
        CheckAbiEventParameters(CheckParameters(params, ParameterCheck::Ready([], map::empty())));
    public_event_signature: (Signature::EventWithPublicParameters(_, params), _) =>
        CheckAbiEventParameters(CheckResourceParameters(params, map::empty(), ParameterCheck::Ready([], map::empty())));
    empty_event_signature: (Signature::EventWithoutParameters(_), _) => AbiCheck::Ready([]);
    unit_effect_signature: (Signature::UnitEffect(_), _) => AbiCheck::Ready([]);
    value_effect_signature: (Signature::ValueEffect(_, result), _) =>
        CheckAbiEffectResult(SupportsEffectResult(EffectResult(result)));
    parameterized_effect_signature: (Signature::UnitEffectWithParameters(_, params), _) =>
        CheckAbiEventParameters(EffectParameters(params));
    parameterized_value_effect: (Signature::ValueEffectWithParameters(_, params, result), _) =>
        JoinAbiMethods(CheckAbiEffectResult(SupportsEffectResult(EffectResult(result))),
            CheckAbiEventParameters(EffectParameters(params)));
}

#[k::function(partial, internal)]
pub fn CheckAbiReceiver(ty: k::Term<TypeRef>, solution: k::Term<Solution>) -> k::Term<Solution>;

#[k::function(total, internal)]
pub fn ProbeAccepts(ty: k::Term<TypeRef>) -> k::Term<Bool>;

#[k::function(total, internal)]
pub fn RecordNarrowedCall(receiver: k::Term<Plan>, solution: k::Term<Solution>) -> k::Term<Solution>;

k::equations! {
    for CheckAbiReceiver;
    #[k::requires(ProbeAccepts(Walk(ty, bindings)))]
    accepted_receiver: (ty, solution @ Solved::Yes(Types::Substitution(bindings, _), _)) => solution;
    #[k::requires(!ProbeAccepts(Walk(ty, bindings)))]
    non_utxo_receiver: (ty, Solved::Yes(Types::Substitution(bindings, _), progress)) =>
        Solved::Error("is-check-requires-utxo", progress);
    earlier_probe_error: (_, solution @ Solved::Error(_, _)) => solution;
}

k::equations! {
    for ProbeAccepts;
    probe_erased_utxo: (Expected::Fixed(AggregateType::AnyUtxo())) => true;
    probe_concrete_utxo: (Expected::Fixed(AggregateType::Resource(_))) => true;
    #[k::equation(owise)]
    probe_non_utxo: (_) => false;
}

k::equations! {
    for RecordNarrowedCall;
    #[k::requires(!set::contains(site, used))]
    first_direct_call: (Pending::NarrowedReceiver(_, _, _, _, site), Solved::Yes(types, Progress::Body(used, warnings, captures, schemes))) =>
        Solved::Yes(types, Progress::Body(set::union(used, set::item(site)), warnings, captures, schemes));
    #[k::requires(set::contains(site, used))]
    repeated_direct_call: (Pending::NarrowedReceiver(_, _, _, _, site), Solved::Yes(_, progress @ Progress::Body(used, _, _, _))) =>
        Solved::Error("linear-abi-method-use", progress);
    // Native counts direct names; grouped receivers still dispatch on the same resource.
    #[k::equation(owise)]
    ordinary_receiver: (_, solution) => solution;
}
