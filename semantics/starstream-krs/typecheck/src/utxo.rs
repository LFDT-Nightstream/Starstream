//! Check UTXO storage, methods, and constructor continuations against their ABI scope.

use crate::abi::{DeclareSignatures, ImplementationSignatures, ImplementedAbis};
use crate::annotations::Annotated;
use crate::artifact::{BodyCheck, CheckBody, CheckedBody, SolveBody};
use crate::declaration::{DeclarationCheck, DefinitionResult};
use crate::names::IdentifierText;
use crate::parameters::{CheckParameters, CheckedParameters, ParameterCheck};
use crate::plan::{Binding, BindingPlace, BoundName, Child, Pending, Plan, PlanUnitReturn, PlanValue};
use crate::types::Expected;
use k::builtin::{Int, List, Map, Set, kequal, list, map, set, string};
use starstream_syntax::abi::{
    AbiImplementation, AbiImplementations, AbiSignatures, Implementation, ImplementationList,
    YieldAbiList, YieldAbis,
};
use starstream_syntax::utxo::{Member, StorageFields, UtxoFields, UtxoMember, UtxoMemberList, UtxoMembers};
use starstream_syntax::{Block, Body, Integer, SourceExpr, SourceIdentifier, TypeAnnotation, UnitSyntax};
use starstream_typed_ast::utxo::{
    ResourceMethod, StorageField, TypedResourceMethod, TypedStorageField, TypedUtxoPart, UtxoPart,
};
use starstream_typed_ast::{Body as TypedBlock, Definition, Expr, ResultType, TypedParameter};
use starstream_typed_ast::value_type::{AggregateType, ValueType};

k::sorts! {
    CheckedFields;
    CheckedParts;
    CheckedMethods;
}

#[k::constructors(sort = CheckedFields, result = k::KResult, internal)]
pub enum FieldsCheck {
    #[k::syntax("#checkedFields({fields}, {bindings})")]
    Ready { fields: List<TypedStorageField>, bindings: Map<SourceIdentifier, Binding> },
    #[k::syntax("#rejectedFields({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedFields")]
    Unsupported(),
}

#[k::constructors(sort = CheckedParts, result = k::KResult, internal)]
pub enum PartsCheck {
    #[k::syntax("#checkedUtxoParts({parts})")]
    Ready { parts: List<TypedUtxoPart> },
    #[k::syntax("#rejectedUtxoParts({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedUtxoParts({reason})")]
    Unsupported { reason: string::String },
}

#[k::constructors(sort = CheckedMethods, result = k::KResult, internal)]
pub enum MethodsCheck {
    #[k::syntax("#checkedUtxoMethods({methods})")]
    Ready { methods: List<TypedResourceMethod> },
    #[k::syntax("#rejectedUtxoMethods({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedUtxoMethods({reason})")]
    Unsupported { reason: string::String },
}

#[k::function(partial, internal)]
pub fn CheckFields(fields: k::Term<UtxoFields>, result: k::Term<CheckedFields>) -> k::Term<CheckedFields>;

#[k::function(partial, internal)]
pub fn AddField(
    name: k::Term<SourceIdentifier>, ty: k::Term<TypeAnnotation>, result: k::Term<CheckedFields>,
) -> k::Term<CheckedFields>;

k::equations! {
    for CheckFields;
    next_field: (StorageFields::Another(name, ty, rest), fields) => CheckFields(rest, AddField(name, ty, fields));
    last_field: (StorageFields::Last(name, ty), fields) => AddField(name, ty, fields);
}

k::equations! {
    for AddField;
    rejected_field: (_, _, FieldsCheck::Rejected(reason)) => FieldsCheck::Rejected(reason);
    unsupported_field: (_, _, FieldsCheck::Unsupported()) => FieldsCheck::Unsupported();
    #[k::requires(map::in_keys(name, bindings))]
    duplicate_field: (name, _, FieldsCheck::Ready(_, bindings)) =>
        FieldsCheck::Rejected("duplicate-storage-field");
    #[k::requires(!map::in_keys(name, bindings))]
    i64_field: (name, Integer::I64(), FieldsCheck::Ready(fields, bindings)) =>
        FieldsCheck::Ready(
            list::concat(fields, list::item(StorageField::Field(IdentifierText(name), Integer::I64()))),
            map::update(bindings, name,
                BoundName::Bound(BindingPlace::Storage(IdentifierText(name)), Expected::Fixed(Integer::I64()), true)));
    #[k::equation(owise)]
    unsupported_field_type: (_, _, _) => FieldsCheck::Unsupported();
}

#[k::function(partial, internal)]
pub fn CheckUtxo(
    name: k::Term<SourceIdentifier>, fields: k::Term<CheckedFields>, members: k::Term<UtxoMembers>,
    abis: k::Term<Map<SourceIdentifier, AbiSignatures>>,
) -> k::Term<DefinitionResult>;

#[k::function(partial, internal)]
pub fn PublishUtxo(
    name: k::Term<string::String>, fields: k::Term<List<TypedStorageField>>, parts: k::Term<CheckedParts>,
) -> k::Term<DefinitionResult>;

k::equations! {
    for CheckUtxo;
    check_members: (name, FieldsCheck::Ready(fields, bindings), members, abis) =>
        PublishUtxo(IdentifierText(name), fields, CheckParts(members, bindings, abis, ImplementedAbis(members, set::empty())));
    rejected_fields: (_, FieldsCheck::Rejected(reason), _, _) => DeclarationCheck::Rejected(reason);
    unsupported_fields: (_, FieldsCheck::Unsupported(), _, _) => DeclarationCheck::Unsupported("storage-field-type");
}

k::equations! {
    for PublishUtxo;
    utxo_definition: (name, fields, PartsCheck::Ready(parts)) => DeclarationCheck::Ready(Definition::Utxo(name, fields, parts));
    rejected_parts: (_, _, PartsCheck::Rejected(reason)) => DeclarationCheck::Rejected(reason);
    unsupported_parts: (_, _, PartsCheck::Unsupported(reason)) => DeclarationCheck::Unsupported(reason);
}

#[k::function(partial, internal)]
pub fn CheckParts(
    members: k::Term<UtxoMembers>, bindings: k::Term<Map<SourceIdentifier, Binding>>,
    abis: k::Term<Map<SourceIdentifier, AbiSignatures>>, implemented: k::Term<Set<SourceIdentifier>>,
) -> k::Term<CheckedParts>;

#[k::function(partial, internal)]
pub fn CheckPart(
    member: k::Term<UtxoMember>, bindings: k::Term<Map<SourceIdentifier, Binding>>,
    abis: k::Term<Map<SourceIdentifier, AbiSignatures>>, implemented: k::Term<Set<SourceIdentifier>>,
) -> k::Term<CheckedParts>;

#[k::function(total, internal)]
pub fn JoinParts(first: k::Term<CheckedParts>, rest: k::Term<CheckedParts>) -> k::Term<CheckedParts>;

k::equations! {
    for CheckParts;
    more_parts: (UtxoMemberList::More(head, rest), bindings, abis, implemented) =>
        JoinParts(CheckPart(head, bindings, abis, implemented), CheckParts(rest, bindings, abis, implemented));
}

#[k::equation]
fn last_part(
    member: UtxoMember, bindings: Map, abis: Map, implemented: Set,
    k::term![CheckParts(member, bindings, abis, implemented)]: k::Term<CheckedParts>,
) -> k::Term<CheckedParts> {
    CheckPart(member, bindings, abis, implemented)
}

k::equations! {
    for JoinParts;
    joined: (PartsCheck::Ready(first), PartsCheck::Ready(rest)) => PartsCheck::Ready(list::concat(first, rest));
    first_rejected: (PartsCheck::Rejected(reason), _) => PartsCheck::Rejected(reason);
    first_unsupported: (PartsCheck::Unsupported(reason), _) => PartsCheck::Unsupported(reason);
    later_rejected: (PartsCheck::Ready(_), PartsCheck::Rejected(reason)) => PartsCheck::Rejected(reason);
    later_unsupported: (PartsCheck::Ready(_), PartsCheck::Unsupported(reason)) => PartsCheck::Unsupported(reason);
}

k::equations! {
    for CheckPart;
    constructor: (Member::Constructor(_, name, body), storage, abis, implemented) =>
        CheckConstructor(IdentifierText(name), body, ParameterCheck::Ready([], map::empty()), storage, abis, implemented);
    parameterized_constructor: (Member::ConstructorWithParameters(_, name, params, body), storage, abis, implemented) =>
        CheckConstructor(IdentifierText(name), body, CheckParameters(params, ParameterCheck::Ready([], map::empty())),
            storage, abis, implemented);
    unit_method: (Member::UnitMethod(name, body), storage, _, _) =>
        PublishPublicMethod(CheckResourceMethod(IdentifierText(name), body, AggregateType::Unit(), storage));
    value_method: (Member::Method(name, ty, body), storage, _, _) =>
        PublishPublicMethod(CheckResourceMethod(IdentifierText(name), body, Annotated(ty), storage));
    #[k::requires(!map::in_keys(abi, abis))]
    unknown_abi: (Member::AbiImpl(abi, _), _, abis, _) => PartsCheck::Rejected("unknown-abi");
    #[k::requires(map::in_keys(abi, abis))]
    abi_implementation: (Member::AbiImpl(abi, methods), storage, abis, _) =>
        CheckAbiImplementation(IdentifierText(abi), map::get(abis, abi), methods, storage);
}

#[k::function(partial, internal)]
pub fn CheckResourceMethod(
    name: k::Term<string::String>, body: k::Term<Body>, result: k::Term<ValueType>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<CheckedMethods>;

#[k::function(total, internal)]
pub fn PublishMethod(name: k::Term<string::String>, body: k::Term<CheckedBody>) -> k::Term<CheckedMethods>;

#[k::function(total, internal)]
pub fn PublishPublicMethod(method: k::Term<CheckedMethods>) -> k::Term<CheckedParts>;

k::equations! {
    for CheckResourceMethod;
    resume_method: (name, Block::Resume(), AggregateType::Unit(), _) =>
        PublishMethod(name, BodyCheck::Ready(ResultType::Unit(), TypedBlock::Resume()));
    #[k::equation(owise)]
    ordinary_method: (name, body, result, bindings) =>
        PublishMethod(name, CheckBody(body, result, bindings));
}

k::equations! {
    for PublishMethod;
    checked_method: (name, BodyCheck::Ready(result, body)) =>
        MethodsCheck::Ready(list::item(ResourceMethod::Method(name, [], result, body)));
    rejected_method: (_, BodyCheck::Rejected(reason)) => MethodsCheck::Rejected(reason);
    unsupported_method: (_, BodyCheck::Unsupported(reason)) => MethodsCheck::Unsupported(reason);
}

k::equations! {
    for PublishPublicMethod;
    public_method: (MethodsCheck::Ready(methods)) =>
        PartsCheck::Ready(list::item(UtxoPart::PublicMethod(list::get(methods, 0))));
    rejected_public_method: (MethodsCheck::Rejected(reason)) => PartsCheck::Rejected(reason);
    unsupported_public_method: (MethodsCheck::Unsupported(reason)) => PartsCheck::Unsupported(reason);
}

#[k::function(partial, internal)]
pub fn CheckAbiImplementation(
    abi: k::Term<string::String>, declared: k::Term<AbiSignatures>, methods: k::Term<AbiImplementations>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<CheckedParts> {
    if kequal::eq(DeclareSignatures(declared, map::empty()), ImplementationSignatures(methods, map::empty())) {
        PublishAbiImplementation(abi, CheckAbiMethods(methods, bindings))
    } else {
        PartsCheck::Rejected("abi-implementation-signature")
    }
}

#[k::function(total, internal)]
pub fn PublishAbiImplementation(abi: k::Term<string::String>, methods: k::Term<CheckedMethods>) -> k::Term<CheckedParts>;

#[k::function(partial, internal)]
pub fn CheckAbiMethods(
    methods: k::Term<AbiImplementations>, bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<CheckedMethods>;

#[k::function(partial, internal)]
pub fn CheckAbiMethod(
    method: k::Term<AbiImplementation>, bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<CheckedMethods>;

#[k::function(total, internal)]
pub fn JoinMethods(first: k::Term<CheckedMethods>, rest: k::Term<CheckedMethods>) -> k::Term<CheckedMethods>;

k::equations! {
    for PublishAbiImplementation;
    implementation: (abi, MethodsCheck::Ready(methods)) =>
        PartsCheck::Ready(list::item(UtxoPart::AbiImplementation(abi, methods)));
    rejected_implementation: (_, MethodsCheck::Rejected(reason)) => PartsCheck::Rejected(reason);
    unsupported_implementation: (_, MethodsCheck::Unsupported(reason)) => PartsCheck::Unsupported(reason);
}

k::equations! {
    for CheckAbiMethods;
    more_methods: (ImplementationList::More(head, rest), bindings) =>
        JoinMethods(CheckAbiMethod(head, bindings), CheckAbiMethods(rest, bindings));
}

#[k::equation]
fn last_abi_method(
    method: AbiImplementation, bindings: Map,
    k::term![CheckAbiMethods(method, bindings)]: k::Term<CheckedMethods>,
) -> k::Term<CheckedMethods> {
    CheckAbiMethod(method, bindings)
}

k::equations! {
    for CheckAbiMethod;
    unit_method: (Implementation::UnitBody(name, body), bindings) =>
        CheckResourceMethod(IdentifierText(name), body, AggregateType::Unit(), bindings);
    empty_method: (Implementation::EmptyBody(name), _) =>
        PublishMethod(IdentifierText(name), BodyCheck::Ready(ResultType::Unit(), TypedBlock::Tail(Expr::Unit())));
    value_method: (Implementation::ValueBody(name, ty, body), bindings) =>
        CheckResourceMethod(IdentifierText(name), body, Annotated(ty), bindings);
}

k::equations! {
    for JoinMethods;
    joined: (MethodsCheck::Ready(first), MethodsCheck::Ready(rest)) => MethodsCheck::Ready(list::concat(first, rest));
    first_rejected: (MethodsCheck::Rejected(reason), _) => MethodsCheck::Rejected(reason);
    first_unsupported: (MethodsCheck::Unsupported(reason), _) => MethodsCheck::Unsupported(reason);
    later_rejected: (MethodsCheck::Ready(_), MethodsCheck::Rejected(reason)) => MethodsCheck::Rejected(reason);
    later_unsupported: (MethodsCheck::Ready(_), MethodsCheck::Unsupported(reason)) => MethodsCheck::Unsupported(reason);
}

#[k::function(partial, internal)]
pub fn CheckConstructor(
    name: k::Term<string::String>, body: k::Term<Body>, parameters: k::Term<CheckedParameters>,
    storage: k::Term<Map<SourceIdentifier, Binding>>, abis: k::Term<Map<SourceIdentifier, AbiSignatures>>,
    implemented: k::Term<Set<SourceIdentifier>>,
) -> k::Term<CheckedParts>;

#[k::function(total, internal)]
pub fn PublishConstructor(
    name: k::Term<string::String>, parameters: k::Term<List<TypedParameter>>, body: k::Term<CheckedBody>,
) -> k::Term<CheckedParts>;

k::equations! {
    for CheckConstructor;
    check_body: (name, body, ParameterCheck::Ready(params, arguments), storage, abis, implemented) =>
        PublishConstructor(name, params, SolveBody(AggregateType::Unit(),
            PlanConstructor(body, map::update_all(storage, arguments), abis, implemented, 1)));
    rejected_parameter: (_, _, ParameterCheck::Rejected(reason), _, _, _) => PartsCheck::Rejected(reason);
    unsupported_parameter: (_, _, ParameterCheck::Unsupported(), _, _, _) => PartsCheck::Unsupported("parameter-type");
}

k::equations! {
    for PublishConstructor;
    constructor: (name, params, BodyCheck::Ready(_, body)) =>
        PartsCheck::Ready(list::item(UtxoPart::Constructor(name, params, body)));
    rejected_body: (_, _, BodyCheck::Rejected(reason)) => PartsCheck::Rejected(reason);
    unsupported_body: (_, _, BodyCheck::Unsupported(reason)) => PartsCheck::Unsupported(reason);
}

#[k::function(partial, internal)]
pub fn PlanConstructor(
    body: k::Term<Body>, bindings: k::Term<Map<SourceIdentifier, Binding>>,
    abis: k::Term<Map<SourceIdentifier, AbiSignatures>>, implemented: k::Term<Set<SourceIdentifier>>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanConstructorStore(
    target: k::Term<Binding>, value: k::Term<SourceExpr>, bindings: k::Term<Map<SourceIdentifier, Binding>>,
    next: k::Term<Plan>, id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanYield(
    names: k::Term<YieldAbis>, abis: k::Term<Map<SourceIdentifier, AbiSignatures>>,
    implemented: k::Term<Set<SourceIdentifier>>, resolved: k::Term<List<string::String>>, next: k::Term<Plan>,
) -> k::Term<Plan>;

k::equations! {
    for PlanConstructor;
    #[k::requires(map::in_keys(name, bindings))]
    write_then_continue: (Block::Assignment(name, value, next), bindings, abis, implemented, id) =>
        PlanConstructorStore(map::get(bindings, name), value, bindings,
            PlanConstructor(next, bindings, abis, implemented, Child(id, 2)), Child(id, 1));
    #[k::requires(!map::in_keys(name, bindings))]
    unknown_storage: (Block::Assignment(name, _, _), bindings, _, _, _) => Pending::Error("unbound-name");
    final_write: (Block::AssignLast(name, value), bindings, abis, implemented, id) =>
        PlanConstructor(Block::Assignment(name, value, UnitSyntax::Unit()), bindings, abis, implemented, id);
    bare_yield: (Block::BareYieldThen(next), bindings, abis, implemented, id) =>
        Pending::Yield([], PlanConstructor(next, bindings, abis, implemented, Child(id, 1)));
    bare_final_yield: (Block::BareYield(), _, _, _, _) =>
        Pending::Yield([], ConstructorEnd());
    explicit_yield: (Block::AbiYieldThen(names, next), bindings, abis, implemented, id) =>
        PlanYield(names, abis, implemented, [], PlanConstructor(next, bindings, abis, implemented, Child(id, 1)));
    explicit_final_yield: (Block::AbiYield(names), _, abis, implemented, _) =>
        PlanYield(names, abis, implemented, [], ConstructorEnd());
    empty_tail: (UnitSyntax::Unit(), _, _, _, _) => ConstructorEnd();
    unit_return: (Block::ReturnUnit(), _, _, _, _) => PlanUnitReturn(AggregateType::Unit());
    #[k::equation(owise)]
    unsupported_constructor_body: (_, _, _, _, _) => Pending::Unsupported();
}

k::equations! {
    for PlanConstructorStore;
    write_field: (BoundName::Bound(BindingPlace::Storage(field), ty, true), value, bindings, next, id) =>
        Pending::StorageWrite(field, PlanValue(value, ty, bindings, id), next);
    #[k::equation(owise)]
    invalid_assignment: (_, _, _, _, _) => Pending::Error("immutable-assignment");
}

k::equations! {
    for PlanYield;
    #[k::requires(map::in_keys(name, abis) && set::contains(name, implemented))]
    append_abi: (YieldAbiList::More(name, rest), abis, implemented, resolved, next) =>
        PlanYield(rest, abis, implemented, list::concat(resolved, list::item(IdentifierText(name))), next);
    #[k::requires(!map::in_keys(name, abis) || !set::contains(name, implemented))]
    unavailable_abi: (YieldAbiList::More(name, _), abis, implemented, _, _) => Pending::Error("unavailable-yield-abi");
}

#[k::equation]
#[k::requires(map::in_keys(name, abis) && set::contains(name, implemented))]
fn last_yielded_abi(
    name: SourceIdentifier, abis: Map, implemented: Set, resolved: List, next: Plan,
    k::term![PlanYield(name, abis, implemented, resolved, next)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Yield(list::concat(resolved, list::item(IdentifierText(name))), next)
}

#[k::equation]
#[k::requires(!map::in_keys(name, abis) || !set::contains(name, implemented))]
fn last_unavailable_abi(
    name: SourceIdentifier, abis: Map, implemented: Set,
    k::term![PlanYield(name, abis, implemented, _, _)]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::Error("unavailable-yield-abi")
}

#[k::function(total, internal)]
pub fn ConstructorEnd() -> k::Term<Plan> {
    Pending::Tail(AggregateType::Unit(), Pending::Unit(Expected::Fixed(AggregateType::Unit())))
}
