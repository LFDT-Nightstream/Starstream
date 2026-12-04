//! Elaborate storage, public capabilities and UTXO continuations from source.

use super::abi::{AbiCapabilities, ElaborateImplementation, ImplementedAbiNames};
use super::elaborate::{
    Binding, BindingName, BindingPlace, BoundName, CheckStorageDisclosure, CodeResult, Collect, ElaborateBody,
    EmitStorageWrite, LowerValue, Mode, OperandResult, Plan, PlanValue, PublicExpression,
    ResolvedCode, ResolvedOperand, ValueContext,
};
use super::types::{Empty, Expected, Solution, Solved};
use super::{Annotated, Block, Body, FormalParameters, IdentifierText, Parameters, SourceExpr};
use crate::image::{
    AggregateType, Capabilities, Capability, Entries, Entrypoints, Instruction,
    Integer, Storage, StorageFields as FieldLayout, ValueType,
};
use k::builtin::{Int, Map, Set, map, set, string};
use starstream_syntax::{BracedBlock, BracedBlockSyntax, SourceIdentifier};
use starstream_syntax::abi::{AbiSignatures, Implementation, YieldAbiList, YieldAbis};
use starstream_syntax::utxo::{
    Member, StorageFields, UtxoFields, UtxoMember, UtxoMemberList, UtxoMembers,
};
use starstream_typecheck::control::BracedContents;

k::sorts! {
    ResourceFields;
    ResourceEntries;
    ResourceDraft;
    CheckedResource;
    MethodEnvironment;
}

#[k::constructors(sort = ResourceFields, result = k::KResult, internal)]
pub enum Fields {
    #[k::syntax("#resourceFields({layout}, {bindings})")]
    Valid {
        layout: FieldLayout,
        bindings: Map<BindingName, Binding>,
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
        declarations: Map<string::String, AbiSignatures>,
        implemented: Set<string::String>,
    },
}

#[k::function(partial, internal)]
pub fn ElaborateFields(
    fields: k::Term<UtxoFields>,
    layout: k::Term<FieldLayout>,
    bindings: k::Term<Map<BindingName, Binding>>,
) -> k::Term<ResourceFields>;

#[k::function(partial, internal)]
pub fn StorageBinding(name: k::Term<SourceIdentifier>) -> k::Term<Binding> {
    BoundName::Bound(
        BindingPlace::Storage(IdentifierText(name)),
        Expected::Fixed(Integer::I64()),
        true,
    )
}

#[k::constructors(sort = ResourceDraft, result = k::KResult, internal)]
pub enum Draft {
    #[k::syntax("#legacyResourceDraft({fields}, {entries}, {point})")]
    Collecting { fields: ResourceFields, entries: ResourceEntries, point: Int },
}

#[k::function(partial, internal)]
pub fn ElaborateResource(
    members: k::Term<UtxoMembers>,
    abis: k::Term<Map<string::String, AbiSignatures>>,
) -> k::Term<CheckedResource> {
    BuildResource(ElaborateMembers(members,
        Methods::Scope(PublicMethods(members, Capability::End()), abis, ImplementedAbiNames(members)),
        Draft::Collecting(Fields::Valid(Storage::End(), map::empty()), Functions::Valid(Entries::End(), Entries::End()), 1)))
}

#[k::function(total, internal)]
pub fn BuildResource(draft: k::Term<ResourceDraft>) -> k::Term<CheckedResource>;

k::equations! {
    for ElaborateFields;
    #[k::requires(!map::in_keys(IdentifierText(name), bindings))]
    another_i64_field: (StorageFields::Another(name, Integer::I64(), rest), layout, bindings) =>
        ElaborateFields(rest, Storage::Field(IdentifierText(name), layout),
            map::update(bindings, IdentifierText(name), StorageBinding(name)));
    #[k::requires(!map::in_keys(IdentifierText(name), bindings))]
    last_i64_field: (StorageFields::Last(name, Integer::I64()), layout, bindings) =>
        Fields::Valid(Storage::Field(IdentifierText(name), layout),
            map::update(bindings, IdentifierText(name), StorageBinding(name)));
    #[k::requires(map::in_keys(IdentifierText(name), bindings))]
    duplicate_field_before_rest: (StorageFields::Another(name, _, _), _, bindings) =>
        Fields::Invalid("duplicate-storage-field");
    #[k::requires(map::in_keys(IdentifierText(name), bindings))]
    duplicate_last_field: (StorageFields::Last(name, _), _, bindings) =>
        Fields::Invalid("duplicate-storage-field");
    #[k::equation(owise)]
    other_field_type: (_, _, _) => Fields::Invalid("unsupported-storage-field-type");
}

k::equations! {
    for BuildResource;
    prepared: (Draft::Collecting(Fields::Valid(layout, _), Functions::Valid(constructors, methods), _)) =>
        Resource::Valid(layout, constructors, methods);
    field_error: (Draft::Collecting(Fields::Invalid(reason), _, _)) => Resource::Invalid(reason);
    entry_error: (Draft::Collecting(Fields::Valid(_, _), Functions::Invalid(reason), _)) => Resource::Invalid(reason);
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
    members: k::Term<UtxoMembers>, methods: k::Term<MethodEnvironment>,
    draft: k::Term<ResourceDraft>,
) -> k::Term<ResourceDraft>;

#[k::function(partial, internal)]
pub fn ElaborateOrderedMember(
    member: k::Term<UtxoMember>, methods: k::Term<MethodEnvironment>,
    draft: k::Term<ResourceDraft>,
) -> k::Term<ResourceDraft>;

#[k::function(partial, internal)]
pub fn ElaborateMember(
    member: k::Term<UtxoMember>,
    bindings: k::Term<Map<BindingName, Binding>>,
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
    elaborate_more_members: (UtxoMemberList::More(member, rest), methods, draft) =>
        ElaborateMembers(rest, methods, ElaborateOrderedMember(member, methods, draft));
}

#[k::equation]
fn elaborate_last_member(
    member: UtxoMember,
    methods: MethodEnvironment,
    draft: ResourceDraft,
    k::term![ElaborateMembers(member, methods, draft)]: k::Term<ResourceDraft>,
) -> k::Term<ResourceDraft> {
    ElaborateOrderedMember(member, methods, draft)
}

k::equations! {
    for ElaborateOrderedMember;
    refused_fields: (_, _, draft @ Draft::Collecting(Fields::Invalid(_), _, _)) => draft;
    refused_entry: (_, _, draft @ Draft::Collecting(Fields::Valid(_, _), Functions::Invalid(_), _)) => draft;
    add_storage: (Member::Storage(section), _, Draft::Collecting(Fields::Valid(layout, bindings),
        entries @ Functions::Valid(_, _), point)) =>
        Draft::Collecting(ElaborateFields(section, layout, bindings), entries, point);
    empty_storage: (Member::EmptyStorage(), _, draft @ Draft::Collecting(Fields::Valid(_, _), Functions::Valid(_, _), _)) => draft;
    #[k::equation(owise)]
    callable: (member, methods, Draft::Collecting(fields @ Fields::Valid(_, bindings),
        entries @ Functions::Valid(_, _), point)) =>
        Draft::Collecting(fields, JoinMembers(entries, ElaborateMember(member, bindings, methods, point)),
            point + MemberYields(member));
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
    constructor: (Member::Constructor(_, Implementation::UnitBody(name, body)), bindings, methods, next_point) =>
        ConstructorEntry(name, ElaborateConstructor(body, bindings, methods, next_point));
    empty_constructor: (Member::Constructor(_, Implementation::EmptyBody(name)), _, _, _) =>
        ConstructorEntry(name, ResolvedCode::Code(Instruction::Retire()));
    #[k::equation(owise)]
    unsupported_constructor: (Member::Constructor(_, _), _, _, _) =>
        Functions::Invalid("unsupported-constructor-signature");
    #[k::requires(map::in_keys(IdentifierText(name), abis))]
    abi_method: (Member::AbiImpl(name, methods), bindings, Methods::Scope(_, abis, _), _) =>
        ElaborateImplementation(map::get(abis, IdentifierText(name)), methods, bindings);
    #[k::requires(!map::in_keys(IdentifierText(name), abis))]
    unknown_abi: (Member::AbiImpl(name, _), _, Methods::Scope(_, abis, _), _) =>
        Functions::Invalid("unknown-abi");
    unit_method: (Member::UnitMethod(name, body), bindings, _, _) =>
        MethodEntry(name, ElaborateMethod(BracedContents(body), AggregateType::Unit(), bindings));
    value_method: (Member::Method(name, ty, body), bindings, _, _) =>
        MethodEntry(name, ElaborateMethod(BracedContents(body), Annotated(ty), bindings));
}

#[k::equation]
fn legacy_constructor_with_parameters(
    name: SourceIdentifier, parameters: Parameters, body: Body, bindings: Map, methods: MethodEnvironment, next_point: Int,
    k::term![ElaborateMember(Member::Constructor(_, Implementation::UnitBodyWithParameters(name, parameters, body)),
        bindings, methods, next_point)]: k::Term<ResourceEntries>,
) -> k::Term<ResourceEntries> {
    ConstructorEntry(name, BindConstructor(parameters, BracedBlockSyntax::Block(body), bindings, map::empty(), 0, methods, next_point))
}

#[k::equation]
fn legacy_empty_constructor_with_parameters(
    name: SourceIdentifier, parameters: Parameters, bindings: Map, methods: MethodEnvironment, next_point: Int,
    k::term![ElaborateMember(Member::Constructor(_, Implementation::EmptyBodyWithParameters(name, parameters)),
        bindings, methods, next_point)]: k::Term<ResourceEntries>,
) -> k::Term<ResourceEntries> {
    ConstructorEntry(name, BindConstructor(parameters, BracedBlockSyntax::EmptyBlock(), bindings, map::empty(), 0, methods, next_point))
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
    bindings: k::Term<Map<BindingName, Binding>>,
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
    body: k::Term<BracedBlock>,
    bindings: k::Term<Map<BindingName, Binding>>,
    declared: k::Term<Map<string::String, Int>>,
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
    #[k::requires(!map::in_keys(IdentifierText(name), declared))]
    next_parameter: (FormalParameters::More(name, ty, rest), body, bindings, declared, slot, methods, next_point) =>
        BindConstructor(rest, body, map::update(bindings, IdentifierText(name), ConstructorArgument(slot, Annotated(ty))),
            map::update(declared, IdentifierText(name), slot), slot + 1, methods, next_point);
    #[k::requires(!map::in_keys(IdentifierText(name), declared))]
    last_parameter: (FormalParameters::Last(name, ty), body, bindings, declared, slot, methods, next_point) =>
        ElaborateBracedConstructor(body, map::update(bindings, IdentifierText(name), ConstructorArgument(slot, Annotated(ty))),
            methods, next_point);
    trailing_parameter: (FormalParameters::TrailingParameter(name, ty), body, bindings, declared, slot, methods, next_point) =>
        BindConstructor(FormalParameters::Last(name, ty), body, bindings, declared, slot, methods, next_point);
    #[k::equation(owise)]
    reused_parameter: (_, _, _, _, _, _, _) => ResolvedCode::Error("duplicate-parameter");
}

#[k::function(partial)]
fn ElaborateBracedConstructor(
    body: k::Term<BracedBlock>, bindings: k::Term<Map<BindingName, Binding>>,
    methods: k::Term<MethodEnvironment>, point: k::Term<Int>,
) -> k::Term<CodeResult>;

k::equations! {
    for ElaborateBracedConstructor;
    braced_constructor_body: (BracedBlockSyntax::Block(body), bindings, methods, point) =>
        ElaborateConstructor(body, bindings, methods, point);
    empty_constructor_body: (BracedBlockSyntax::EmptyBlock(), _, _, _) =>
        ResolvedCode::Code(Instruction::Retire());
}

#[k::function(total, internal)]
pub fn MemberYields(member: k::Term<UtxoMember>) -> k::Term<Int>;

#[k::function(total, internal)]
pub fn YieldCount(body: k::Term<Body>) -> k::Term<Int>;

k::equations! {
    for MemberYields;
    constructor_yields: (Member::Constructor(_, Implementation::UnitBody(_, body))) => YieldCount(body);
    constructor_with_parameters_yields: (Member::Constructor(_, Implementation::UnitBodyWithParameters(_, _, body))) => YieldCount(body);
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
    bindings: k::Term<Map<BindingName, Binding>>,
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
    bindings: k::Term<Map<BindingName, Binding>>,
    next: k::Term<CodeResult>,
) -> k::Term<CodeResult>;

#[k::function(partial, internal)]
pub fn SolveStorageValue(
    plan: k::Term<Plan>,
    solution: k::Term<Solution>,
) -> k::Term<OperandResult>;

k::equations! {
    for ElaborateConstructor;
    #[k::requires(map::in_keys(IdentifierText(name), bindings))]
    store_then: (Block::Assignment(name, value, next), bindings, methods, point) =>
        ConstructorWrite(map::get(bindings, IdentifierText(name)), value, bindings, ElaborateConstructor(next, bindings, methods, point));
    #[k::requires(map::in_keys(IdentifierText(name), bindings))]
    final_store: (Block::AssignLast(name, value), bindings, _, _) =>
        ConstructorWrite(map::get(bindings, IdentifierText(name)), value, bindings, ResolvedCode::Code(Instruction::Retire()));
    #[k::requires(!map::in_keys(IdentifierText(name), bindings))]
    unknown_store: (Block::Assignment(name, _, _), bindings, _, _) => ResolvedCode::Error("unbound-name");
    #[k::requires(!map::in_keys(IdentifierText(name), bindings))]
    unknown_last_store: (Block::AssignLast(name, _), bindings, _, _) => ResolvedCode::Error("unbound-name");
    yield_then: (Block::BareYieldThen(next), bindings, methods, point) =>
        BeforeYield(point, LegacyPublicCapabilities(methods), ElaborateConstructor(next, bindings, methods, point + 1));
    yield_last: (Block::BareYield(), _, methods, point) =>
        ResolvedCode::Code(Instruction::Suspend(point, LegacyPublicCapabilities(methods), Instruction::Retire()));
    explicit_yield_then: (Block::AbiYieldThen(abis, next), bindings, methods, point) =>
        BeforeExplicitYield(abis, methods, LegacyPublicCapabilities(methods),
            point, ElaborateConstructor(next, bindings, methods, point + 1));
    explicit_last_yield: (Block::AbiYield(abis), _, methods, point) =>
        BeforeExplicitYield(abis, methods, LegacyPublicCapabilities(methods),
            point, ResolvedCode::Code(Instruction::Retire()));
    retire: (Block::ReturnUnit(), _, _, _) => ResolvedCode::Code(Instruction::Retire());
    #[k::equation(owise)]
    unsupported_body: (_, _, _, _) => ResolvedCode::Error("unsupported-constructor-body");
}

k::equations! {
    for ConstructorWrite;
    store_field: (BoundName::Bound(BindingPlace::Storage(field), ty, true), value, bindings, next) =>
        EmitStorageWrite(field, SolveStorageValue(
            PlanValue(value, ty, ValueContext::Scope(bindings, AggregateType::Unit(), Mode::Ordinary()), 1),
            Collect(PlanValue(value, ty, ValueContext::Scope(bindings, AggregateType::Unit(), Mode::Ordinary()), 1), Empty())), next);
    #[k::equation(owise)]
    immutable_target: (_, _, _, _) => ResolvedCode::Error("immutable-assignment");
}

k::equations! {
    for SolveStorageValue;
    known_storage_value: (plan, Solved::Yes(types, _)) => CheckStorageDisclosure(LowerValue(plan, types), PublicExpression(plan));
    invalid_storage_value: (_, Solved::Error(reason, _)) =>
        ResolvedOperand::Error(super::elaborate::LegacyTypeReason(reason));
}

k::equations! {
    for BeforeYield;
    suspend_until: (point, methods, ResolvedCode::Code(next)) =>
        ResolvedCode::Code(Instruction::Suspend(point, methods, next));
    invalid_after_yield: (_, _, ResolvedCode::Error(reason)) => ResolvedCode::Error(reason);
}

#[k::function(total, internal)]
pub fn LegacyPublicCapabilities(methods: k::Term<MethodEnvironment>) -> k::Term<Capabilities>;

k::equations! {
    for LegacyPublicCapabilities;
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
    #[k::requires(map::in_keys(IdentifierText(abi), declarations) && set::contains(IdentifierText(abi), implemented))]
    more_yielded_abis: (YieldAbiList::More(abi, rest), Methods::Scope(public, declarations, implemented), capabilities, point, next) =>
        BeforeExplicitYield(rest, Methods::Scope(public, declarations, implemented),
            AbiCapabilities(map::get(declarations, IdentifierText(abi)), capabilities), point, next);
    #[k::requires(!map::in_keys(IdentifierText(abi), declarations) || !set::contains(IdentifierText(abi), implemented))]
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
    #[k::requires(map::in_keys(IdentifierText(abi), declarations) && set::contains(IdentifierText(abi), implemented))]
    attach_last_abi: (abi, Methods::Scope(_, declarations, implemented), capabilities, point, next) =>
        BeforeYield(point, AbiCapabilities(map::get(declarations, IdentifierText(abi)), capabilities), next);
    #[k::requires(!map::in_keys(IdentifierText(abi), declarations) || !set::contains(IdentifierText(abi), implemented))]
    missing_last_abi: (abi, Methods::Scope(_, declarations, implemented), _, _, _) =>
        ResolvedCode::Error("unavailable-yield-abi");
}
