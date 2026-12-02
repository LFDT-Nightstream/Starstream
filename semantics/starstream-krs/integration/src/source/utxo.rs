//! Elaborate storage, public capabilities and UTXO continuations from source.

use super::abi::{AbiCapabilities, ElaborateImplementation, ImplementedAbis};
use super::elaborate::{
    Binding, BindingPlace, BoundName, CheckStorageDisclosure, CodeResult, Collect, ElaborateBody,
    EmitStorageWrite, LowerValue, OperandResult, Plan, PlanValue, PublicStorageValue, ResolvedCode,
    ResolvedOperand,
};
use super::types::{Empty, Expected, Solution, Solved};
use super::{Annotated, Block, Body, FormalParameters, IdentifierText, Parameters, SourceExpr};
use crate::image::{
    AggregateType, Capabilities, Capability, Entries, Entrypoints, Instruction,
    Integer, Storage, StorageFields as FieldLayout, ValueType,
};
use k::builtin::{Int, Map, Set, map, set, string};
use starstream_syntax::SourceIdentifier;
use starstream_syntax::abi::{AbiSignatures, YieldAbiList, YieldAbis};
use starstream_syntax::utxo::{
    Member, StorageFields, UtxoFields, UtxoMember, UtxoMemberList, UtxoMembers,
};

k::sorts! {
    ResourceFields;
    ResourceEntries;
    CheckedResource;
    MethodEnvironment;
}

#[k::constructors(sort = ResourceFields, result = k::KResult, internal)]
pub enum Fields {
    #[k::syntax("#resourceFields({layout}, {bindings})")]
    Valid {
        layout: FieldLayout,
        bindings: Map<SourceIdentifier, Binding>,
    },
    #[k::syntax("#resourceFieldError({reason})")]
    Invalid { reason: string::String },
}

#[k::constructors(sort = ResourceEntries, result = k::KResult, internal)]
pub enum Functions {
    #[k::syntax("#resourceEntries({constructors}, {methods})")]
    Valid {
        constructors: Entrypoints,
        methods: Entrypoints,
    },
    #[k::syntax("#resourceEntryError({reason})")]
    Invalid { reason: string::String },
}

#[k::constructors(sort = CheckedResource, result = k::KResult, internal)]
pub enum Resource {
    #[k::syntax("#resourceDefinition({layout}, {constructors}, {methods})")]
    Valid {
        layout: FieldLayout,
        constructors: Entrypoints,
        methods: Entrypoints,
    },
    #[k::syntax("#resourceError({reason})")]
    Invalid { reason: string::String },
}

#[k::constructors(sort = MethodEnvironment, result = k::KResult, internal)]
pub enum Methods {
    #[k::syntax("#methodScope({public}, {declarations}, {implemented})")]
    Scope {
        public: Capabilities,
        declarations: Map<SourceIdentifier, AbiSignatures>,
        implemented: Set<SourceIdentifier>,
    },
}

#[k::function(partial, internal)]
pub fn ElaborateFields(
    fields: k::Term<UtxoFields>,
    layout: k::Term<FieldLayout>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<ResourceFields>;

#[k::function(partial, internal)]
pub fn StorageBinding(name: k::Term<SourceIdentifier>) -> k::Term<Binding> {
    BoundName::Bound(
        BindingPlace::Storage(IdentifierText(name)),
        Expected::Fixed(Integer::I64()),
        true,
    )
}

#[k::function(partial, internal)]
pub fn ElaborateResource(
    fields: k::Term<ResourceFields>,
    members: k::Term<UtxoMembers>,
    abis: k::Term<Map<SourceIdentifier, AbiSignatures>>,
) -> k::Term<CheckedResource>;

#[k::function(partial, internal)]
pub fn BuildResource(
    layout: k::Term<FieldLayout>,
    entries: k::Term<ResourceEntries>,
) -> k::Term<CheckedResource>;

k::equations! {
    for ElaborateFields;
    #[k::requires(!map::in_keys(name, bindings))]
    another_i64_field: (StorageFields::Another(name, Integer::I64(), rest), layout, bindings) =>
        ElaborateFields(rest, Storage::Field(IdentifierText(name), layout),
            map::update(bindings, name, StorageBinding(name)));
    #[k::requires(!map::in_keys(name, bindings))]
    last_i64_field: (StorageFields::Last(name, Integer::I64()), layout, bindings) =>
        Fields::Valid(Storage::Field(IdentifierText(name), layout),
            map::update(bindings, name, StorageBinding(name)));
    #[k::requires(map::in_keys(name, bindings))]
    duplicate_field_before_rest: (StorageFields::Another(name, _, _), _, bindings) =>
        Fields::Invalid("duplicate-storage-field");
    #[k::requires(map::in_keys(name, bindings))]
    duplicate_last_field: (StorageFields::Last(name, _), _, bindings) =>
        Fields::Invalid("duplicate-storage-field");
    #[k::equation(owise)]
    other_field_type: (_, _, _) => Fields::Invalid("unsupported-storage-field-type");
}

k::equations! {
    for ElaborateResource;
    bad_fields: (Fields::Invalid(reason), _, _) => Resource::Invalid(reason);
    compile_members: (Fields::Valid(layout, bindings), members, abis) =>
        BuildResource(layout, ElaborateMembers(members, bindings,
            Methods::Scope(PublicMethods(members, Capability::End()), abis, ImplementedAbis(members, set::empty())), 1));
}

k::equations! {
    for BuildResource;
    entries_ok: (layout, Functions::Valid(constructors, methods)) => Resource::Valid(layout, constructors, methods);
    entries_error: (_, Functions::Invalid(reason)) => Resource::Invalid(reason);
}

#[k::function(partial, internal)]
pub fn PublicMethods(
    members: k::Term<UtxoMembers>,
    methods: k::Term<Capabilities>,
) -> k::Term<Capabilities>;

#[k::function(total, internal)]
pub fn AddPublicMethod(
    member: k::Term<UtxoMember>,
    methods: k::Term<Capabilities>,
) -> k::Term<Capabilities>;

#[k::function(partial, internal)]
pub fn ElaborateMembers(
    members: k::Term<UtxoMembers>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
    methods: k::Term<MethodEnvironment>,
    next_point: k::Term<Int>,
) -> k::Term<ResourceEntries>;

#[k::function(partial, internal)]
pub fn ElaborateMember(
    member: k::Term<UtxoMember>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
    methods: k::Term<MethodEnvironment>,
    next_point: k::Term<Int>,
) -> k::Term<ResourceEntries>;

#[k::function(partial, internal)]
pub fn JoinMembers(
    first: k::Term<ResourceEntries>,
    rest: k::Term<ResourceEntries>,
) -> k::Term<ResourceEntries>;

#[k::function(total, internal)]
pub fn AppendEntries(
    first: k::Term<Entrypoints>,
    rest: k::Term<Entrypoints>,
) -> k::Term<Entrypoints>;

#[k::function(total, internal)]
pub fn ConstructorEntry(
    name: k::Term<SourceIdentifier>,
    body: k::Term<CodeResult>,
) -> k::Term<ResourceEntries>;

#[k::function(total, internal)]
pub fn MethodEntry(
    name: k::Term<SourceIdentifier>,
    body: k::Term<CodeResult>,
) -> k::Term<ResourceEntries>;

k::equations! {
    for PublicMethods;
    more_public_methods: (UtxoMemberList::More(member, rest), methods) =>
        PublicMethods(rest, AddPublicMethod(member, methods));
}

#[k::equation]
fn last_public_method(
    member: UtxoMember,
    methods: Capabilities,
    k::term![PublicMethods(member, methods)]: k::Term<Capabilities>,
) -> k::Term<Capabilities> {
    AddPublicMethod(member, methods)
}

k::equations! {
    for AddPublicMethod;
    public_scalar_method: (Member::Method(name, _, _), methods) =>
        Capability::Method(IdentifierText(name), methods);
    public_unit_method: (Member::UnitMethod(name, _), methods) =>
        Capability::Method(IdentifierText(name), methods);
    #[k::equation(owise)]
    no_public_capability: (_, methods) => methods;
}

k::equations! {
    for ElaborateMembers;
    elaborate_more_members: (UtxoMemberList::More(member, rest), bindings, methods, next_point) =>
        JoinMembers(ElaborateMember(member, bindings, methods, next_point),
            ElaborateMembers(rest, bindings, methods, next_point + MemberYields(member)));
}

#[k::equation]
fn elaborate_last_member(
    member: UtxoMember,
    bindings: Map,
    methods: MethodEnvironment,
    next_point: Int,
    k::term![ElaborateMembers(member, bindings, methods, next_point)]: k::Term<ResourceEntries>,
) -> k::Term<ResourceEntries> {
    ElaborateMember(member, bindings, methods, next_point)
}

k::equations! {
    for JoinMembers;
    join_entries: (Functions::Valid(constructors, methods), Functions::Valid(other_constructors, other_methods)) =>
        Functions::Valid(AppendEntries(constructors, other_constructors), AppendEntries(methods, other_methods));
    first_member_error: (Functions::Invalid(reason), _) => Functions::Invalid(reason);
    later_member_error: (Functions::Valid(_, _), Functions::Invalid(reason)) => Functions::Invalid(reason);
}

k::equations! {
    for AppendEntries;
    append_entry: (Entries::Entry(name, body, next), rest) => Entries::Entry(name, body, AppendEntries(next, rest));
    append_after_last: (Entries::End(), rest) => rest;
}

k::equations! {
    for ElaborateMember;
    constructor: (Member::Constructor(_, name, body), bindings, methods, next_point) =>
        ConstructorEntry(name, ElaborateConstructor(body, bindings, methods, next_point));
    constructor_with_parameters: (Member::ConstructorWithParameters(_, name, parameters, body), bindings, methods, next_point) =>
        ConstructorEntry(name, BindConstructor(parameters, body, bindings, map::empty(), 0, methods, next_point));
    #[k::requires(map::in_keys(name, abis))]
    abi_method: (Member::AbiImpl(name, methods), bindings, Methods::Scope(_, abis, _), _) =>
        ElaborateImplementation(map::get(abis, name), methods, bindings);
    #[k::requires(!map::in_keys(name, abis))]
    unknown_abi: (Member::AbiImpl(name, _), _, Methods::Scope(_, abis, _), _) =>
        Functions::Invalid("unknown-abi");
    unit_method: (Member::UnitMethod(name, body), bindings, _, _) =>
        MethodEntry(name, ElaborateMethod(body, AggregateType::Unit(), bindings));
    value_method: (Member::Method(name, ty, body), bindings, _, _) =>
        MethodEntry(name, ElaborateMethod(body, Annotated(ty), bindings));
}

k::equations! {
    for ConstructorEntry;
    valid_constructor: (name, ResolvedCode::Code(body)) =>
        Functions::Valid(Entries::Entry(IdentifierText(name), body, Entries::End()), Entries::End());
    bad_constructor: (_, ResolvedCode::Error(reason)) => Functions::Invalid(reason);
}

k::equations! {
    for MethodEntry;
    valid_method: (name, ResolvedCode::Code(body)) =>
        Functions::Valid(Entries::End(), Entries::Entry(IdentifierText(name), body, Entries::End()));
    bad_method: (_, ResolvedCode::Error(reason)) => Functions::Invalid(reason);
}

#[k::function(partial, internal)]
pub fn ElaborateMethod(
    body: k::Term<Body>,
    result: k::Term<ValueType>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
) -> k::Term<CodeResult>;

k::equations! {
    for ElaborateMethod;
    unit_resume: (Block::Resume(), AggregateType::Unit(), _) => ResolvedCode::Code(Instruction::Resume());
    #[k::equation(owise)]
    ordinary_method: (body, result, bindings) => ElaborateBody(body, result, bindings);
}

#[k::function(partial, internal)]
pub fn BindConstructor(
    parameters: k::Term<Parameters>,
    body: k::Term<Body>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
    declared: k::Term<Map<SourceIdentifier, Int>>,
    slot: k::Term<Int>,
    methods: k::Term<MethodEnvironment>,
    next_point: k::Term<Int>,
) -> k::Term<CodeResult>;

#[k::function(partial, internal)]
pub fn ConstructorArgument(slot: k::Term<Int>, ty: k::Term<ValueType>) -> k::Term<Binding> {
    BoundName::Bound(BindingPlace::Argument(slot), Expected::Fixed(ty), false)
}

k::equations! {
    for BindConstructor;
    #[k::requires(!map::in_keys(name, declared))]
    next_parameter: (FormalParameters::More(name, ty, rest), body, bindings, declared, slot, methods, next_point) =>
        BindConstructor(rest, body, map::update(bindings, name, ConstructorArgument(slot, Annotated(ty))),
            map::update(declared, name, slot), slot + 1, methods, next_point);
    #[k::requires(!map::in_keys(name, declared))]
    last_parameter: (FormalParameters::Last(name, ty), body, bindings, declared, slot, methods, next_point) =>
        ElaborateConstructor(body, map::update(bindings, name, ConstructorArgument(slot, Annotated(ty))),
            methods, next_point);
    #[k::equation(owise)]
    reused_parameter: (_, _, _, _, _, _, _) => ResolvedCode::Error("duplicate-parameter");
}

#[k::function(total, internal)]
pub fn MemberYields(member: k::Term<UtxoMember>) -> k::Term<Int>;

#[k::function(total, internal)]
pub fn YieldCount(body: k::Term<Body>) -> k::Term<Int>;

k::equations! {
    for MemberYields;
    constructor_yields: (Member::Constructor(_, _, body)) => YieldCount(body);
    constructor_with_parameters_yields: (Member::ConstructorWithParameters(_, _, _, body)) => YieldCount(body);
    #[k::equation(owise)]
    method_yields: (_) => 0;
}

k::equations! {
    for YieldCount;
    after_store: (Block::Assignment(_, _, next)) => YieldCount(next);
    another_yield: (Block::BareYieldThen(next)) => 1 + YieldCount(next);
    last_yield: (Block::BareYield()) => 1;
    another_abi_yield: (Block::AbiYieldThen(_, next)) => 1 + YieldCount(next);
    last_abi_yield: (Block::AbiYield(_)) => 1;
    #[k::equation(owise)]
    no_more_yields: (_) => 0;
}

#[k::function(partial, internal)]
pub fn ElaborateConstructor(
    body: k::Term<Body>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
    methods: k::Term<MethodEnvironment>,
    point: k::Term<Int>,
) -> k::Term<CodeResult>;

#[k::function(total, internal)]
pub fn BeforeYield(
    point: k::Term<Int>,
    methods: k::Term<Capabilities>,
    next: k::Term<CodeResult>,
) -> k::Term<CodeResult>;

#[k::function(partial, internal)]
pub fn ConstructorWrite(
    binding: k::Term<Binding>,
    value: k::Term<SourceExpr>,
    bindings: k::Term<Map<SourceIdentifier, Binding>>,
    next: k::Term<CodeResult>,
) -> k::Term<CodeResult>;

#[k::function(partial, internal)]
pub fn SolveStorageValue(
    plan: k::Term<Plan>,
    solution: k::Term<Solution>,
) -> k::Term<OperandResult>;

k::equations! {
    for ElaborateConstructor;
    #[k::requires(map::in_keys(name, bindings))]
    store_then: (Block::Assignment(name, value, next), bindings, methods, point) =>
        ConstructorWrite(map::get(bindings, name), value, bindings, ElaborateConstructor(next, bindings, methods, point));
    #[k::requires(map::in_keys(name, bindings))]
    final_store: (Block::AssignLast(name, value), bindings, _, _) =>
        ConstructorWrite(map::get(bindings, name), value, bindings, ResolvedCode::Code(Instruction::Retire()));
    #[k::requires(!map::in_keys(name, bindings))]
    unknown_store: (Block::Assignment(name, _, _), bindings, _, _) => ResolvedCode::Error("unbound-name");
    #[k::requires(!map::in_keys(name, bindings))]
    unknown_last_store: (Block::AssignLast(name, _), bindings, _, _) => ResolvedCode::Error("unbound-name");
    yield_then: (Block::BareYieldThen(next), bindings, methods, point) =>
        BeforeYield(point, PublicCapabilities(methods), ElaborateConstructor(next, bindings, methods, point + 1));
    yield_last: (Block::BareYield(), _, methods, point) =>
        ResolvedCode::Code(Instruction::Suspend(point, PublicCapabilities(methods), Instruction::Retire()));
    explicit_yield_then: (Block::AbiYieldThen(abis, next), bindings, methods, point) =>
        BeforeExplicitYield(abis, methods, PublicCapabilities(methods),
            point, ElaborateConstructor(next, bindings, methods, point + 1));
    explicit_last_yield: (Block::AbiYield(abis), _, methods, point) =>
        BeforeExplicitYield(abis, methods, PublicCapabilities(methods),
            point, ResolvedCode::Code(Instruction::Retire()));
    retire: (Block::ReturnUnit(), _, _, _) => ResolvedCode::Code(Instruction::Retire());
    #[k::equation(owise)]
    unsupported_body: (_, _, _, _) => ResolvedCode::Error("unsupported-constructor-body");
}

k::equations! {
    for ConstructorWrite;
    store_field: (BoundName::Bound(BindingPlace::Storage(field), ty, true), value, bindings, next) =>
        EmitStorageWrite(field, SolveStorageValue(PlanValue(value, ty, bindings, 1),
            Collect(PlanValue(value, ty, bindings, 1), Empty())), next);
    #[k::equation(owise)]
    immutable_target: (_, _, _, _) => ResolvedCode::Error("immutable-assignment");
}

k::equations! {
    for SolveStorageValue;
    known_storage_value: (plan, Solved::Yes(types)) => CheckStorageDisclosure(LowerValue(plan, types), PublicStorageValue(plan));
    invalid_storage_value: (_, Solved::Error(reason)) => ResolvedOperand::Error(reason);
}

k::equations! {
    for BeforeYield;
    suspend_until: (point, methods, ResolvedCode::Code(next)) =>
        ResolvedCode::Code(Instruction::Suspend(point, methods, next));
    invalid_after_yield: (_, _, ResolvedCode::Error(reason)) => ResolvedCode::Error(reason);
}

#[k::function(total, internal)]
pub fn PublicCapabilities(methods: k::Term<MethodEnvironment>) -> k::Term<Capabilities>;

k::equations! {
    for PublicCapabilities;
    public_only: (Methods::Scope(public, _, _)) => public;
}

#[k::function(partial, internal)]
pub fn BeforeExplicitYield(
    abis: k::Term<YieldAbis>,
    methods: k::Term<MethodEnvironment>,
    capabilities: k::Term<Capabilities>,
    point: k::Term<Int>,
    next: k::Term<CodeResult>,
) -> k::Term<CodeResult>;

#[k::function(partial, internal)]
pub fn BeforeLastAbi(
    abi: k::Term<SourceIdentifier>,
    methods: k::Term<MethodEnvironment>,
    capabilities: k::Term<Capabilities>,
    point: k::Term<Int>,
    next: k::Term<CodeResult>,
) -> k::Term<CodeResult>;

k::equations! {
    for BeforeExplicitYield;
    #[k::requires(map::in_keys(abi, declarations) && set::contains(abi, implemented))]
    more_yielded_abis: (YieldAbiList::More(abi, rest), Methods::Scope(public, declarations, implemented), capabilities, point, next) =>
        BeforeExplicitYield(rest, Methods::Scope(public, declarations, implemented),
            AbiCapabilities(map::get(declarations, abi), capabilities), point, next);
    #[k::requires(!map::in_keys(abi, declarations) || !set::contains(abi, implemented))]
    missing_earlier_abi: (YieldAbiList::More(abi, _), Methods::Scope(_, declarations, implemented), _, _, _) =>
        ResolvedCode::Error("unavailable-yield-abi");
}

#[k::equation]
fn last_abi_in_yield(
    abi: SourceIdentifier,
    methods: MethodEnvironment,
    capabilities: Capabilities,
    point: Int,
    next: CodeResult,
    k::term![BeforeExplicitYield(abi, methods, capabilities, point, next)]: k::Term<CodeResult>,
) -> k::Term<CodeResult> {
    BeforeLastAbi(abi, methods, capabilities, point, next)
}

k::equations! {
    for BeforeLastAbi;
    #[k::requires(map::in_keys(abi, declarations) && set::contains(abi, implemented))]
    attach_last_abi: (abi, Methods::Scope(_, declarations, implemented), capabilities, point, next) =>
        BeforeYield(point, AbiCapabilities(map::get(declarations, abi), capabilities), next);
    #[k::requires(!map::in_keys(abi, declarations) || !set::contains(abi, implemented))]
    missing_last_abi: (abi, Methods::Scope(_, declarations, implemented), _, _, _) =>
        ResolvedCode::Error("unavailable-yield-abi");
}
