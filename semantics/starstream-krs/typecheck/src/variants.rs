//! Resolve enum variants and scope their payload bindings.

use crate::control::{ArmPlan, PlannedArm};
use crate::invoke::FindBinding;
use crate::names::IdentifierText;
use crate::plan::{ValueScope, Binding, BindingName, BindingPlace, BodyDestination, BoundName, Child, Lexical, Pending, Plan, PlanBody, PlanValue, Qualified};
use crate::qualified::VariantParameterTypes;
use crate::record::{ConstructRecord, FieldTypes, InitializerState, ReadInitializers};
use crate::types::{Expected, Prelude, RefMembers, Shape, TypeRef, TypeRefs};
use k::builtin::{Int, List, Map, Set, kequal, list, map, set, string};
use starstream_syntax::aggregate::Initializers;
use starstream_syntax::pattern::{
    Field as SourceField, PatternArgumentList, PatternArguments, PatternField, PatternFieldList, PatternFields,
    Structure, StructuredBindingPattern,
};
use starstream_syntax::{ActualArguments, Arguments, BindingPattern, Body, Scope, ScopedName, SourceExpr, SourceIdentifier};
use starstream_typed_ast::aggregate::{EnumVariant, Field, Payload, RecordField, Variant, VariantPayload};
use starstream_typed_ast::structural_type::StructuralType;
use starstream_typed_ast::value_type::{AggregateType, ValueType};

k::sorts! { VariantSelection; PlannedVariantBinding; VariantBindings; }

#[k::constructors(sort = VariantSelection, result = k::KResult, internal)]
pub enum Selected {
    #[k::syntax("#knownVariant({index}, {payload}, {ty})")]
    Known { index: Int, payload: VariantPayload, ty: ValueType },
    #[k::syntax("#preludeOptionNone")]
    OptionNone(),
    #[k::syntax("#preludeOptionSome")]
    OptionSome(),
    #[k::syntax("#preludeResultCase({index})")]
    ResultCase { index: Int },
    #[k::syntax("#unknownVariant")]
    Unknown(),
    #[k::syntax("#missingVariantNamespace({name})")]
    MissingNamespace { name: string::String },
    #[k::syntax("#unsupportedVariantScope")]
    Unsupported(),
}

#[k::constructors(sort = PlannedVariantBinding, result = k::KResult, internal)]
pub enum FieldSlot {
    #[k::syntax("#plannedVariantField({index}, {slot}, {ty})")]
    Field { index: Int, slot: Int, ty: TypeRef },
    #[k::syntax("#plannedNestedVariantField({index}, {ty}, {tag}, {count}, {bindings})")]
    Nested { index: Int, ty: TypeRef, tag: Int, count: Int, bindings: List<PlannedVariantBinding> },
}

#[k::constructors(sort = VariantBindings, result = k::KResult, internal)]
pub enum BoundFields {
    #[k::syntax("#variantBoundFields({pending}, {seen}, {bindings}, {scope})")]
    Ready {
        pending: Map<string::String, PlannedVariantBinding>, seen: Set<string::String>,
        bindings: List<PlannedVariantBinding>, scope: crate::plan::Scope,
    },
    #[k::syntax("#positionalVariantBindings({bindings}, {scope})")]
    Positional { bindings: List<PlannedVariantBinding>, scope: crate::plan::Scope },
    #[k::syntax("#variantFieldError({reason})")]
    Error { reason: string::String },
    #[k::syntax("#variantFieldUnsupported")]
    Unsupported(),
}

#[k::function(partial, internal)]
pub fn SelectVariant(name: k::Term<ScopedName>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<VariantSelection>;

#[k::equation]
#[k::requires(map::in_keys(Qualified::Type(IdentifierText(owner)), scope)
    || map::in_keys(Qualified::Namespace(IdentifierText(owner)), scope))]
fn select_local_variant(
    owner: SourceIdentifier, name: SourceIdentifier, scope: Map,
    k::term![SelectVariant(Scope::Qualified(owner, name), scope)]: k::Term<VariantSelection>,
) -> k::Term<VariantSelection> {
    VariantOfType(FindBinding(scope, Qualified::Type(IdentifierText(owner))), IdentifierText(name))
}

#[k::equation]
#[k::requires(!map::in_keys(Qualified::Type(IdentifierText(owner)), scope)
    && !map::in_keys(Qualified::Namespace(IdentifierText(owner)), scope))]
fn missing_local_variant_namespace(
    owner: SourceIdentifier, name: SourceIdentifier, scope: Map,
    k::term![SelectVariant(Scope::Qualified(owner, name), scope)]: k::Term<VariantSelection>,
) -> k::Term<VariantSelection> {
    Selected::MissingNamespace(IdentifierText(owner))
}

k::equations! {
    for SelectVariant;
    #[k::equation(owise)]
    nested_variant_path: (_, _) => Selected::Unsupported();
}

#[k::function(partial, internal)]
pub fn VariantOfType(binding: k::Term<Binding>, name: k::Term<string::String>) -> k::Term<VariantSelection>;

k::equations! {
    for VariantOfType;
    find_enum_variant: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(ty @ AggregateType::Enum(_, variants)), _), name) =>
        FindVariant(variants, 0, name, ty);
    prelude_none_pattern: (BoundName::PreludeOption(), "None") => Selected::OptionNone();
    prelude_some_pattern: (BoundName::PreludeOption(), "Some") => Selected::OptionSome();
    prelude_ok_pattern: (BoundName::PreludeResult(), "Ok") => Selected::ResultCase(0);
    prelude_err_pattern: (BoundName::PreludeResult(), "Err") => Selected::ResultCase(1);
    #[k::requires(string::ne(name, "None"))]
    #[k::requires(string::ne(name, "Some"))]
    unknown_prelude_variant: (BoundName::PreludeOption(), name) => Selected::Unknown();
    #[k::requires(string::ne(name, "Ok"))]
    #[k::requires(string::ne(name, "Err"))]
    unknown_result_variant: (BoundName::PreludeResult(), name) => Selected::Unknown();
    #[k::equation(owise)]
    variant_requires_enum: (_, _) => Selected::Unsupported();
}

#[k::function(partial, internal)]
pub fn FindVariant(
    variants: k::Term<List<EnumVariant>>, index: k::Term<Int>, name: k::Term<string::String>, ty: k::Term<ValueType>,
) -> k::Term<VariantSelection>;

#[k::function(partial, internal)]
pub fn FindVariantCase(
    variant: k::Term<EnumVariant>, variants: k::Term<List<EnumVariant>>, index: k::Term<Int>,
    name: k::Term<string::String>, ty: k::Term<ValueType>,
) -> k::Term<VariantSelection>;

k::equations! {
    for FindVariant;
    #[k::requires(index < list::size(variants))]
    next_variant: (variants, index, name, ty) => FindVariantCase(list::get(variants, index), variants, index, name, ty);
    #[k::requires(index == list::size(variants))]
    missing_variant: (variants, index, _, _) => Selected::Unknown();
}

k::equations! {
    for FindVariantCase;
    #[k::requires(string::eq(candidate, name))]
    selected_variant: (Variant::Case(candidate, payload), _, index, name, ty) => Selected::Known(index, payload, ty);
    #[k::requires(string::ne(candidate, name))]
    other_variant: (Variant::Case(candidate, _), variants, index, name, ty) => FindVariant(variants, index + 1, name, ty);
}

#[k::function(total, internal)]
pub fn PlanUnitVariant(variant: k::Term<VariantSelection>, expected: k::Term<TypeRef>, site: k::Term<Int>) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanPreludeVariantCall(
    variant: k::Term<VariantSelection>, arguments: k::Term<Arguments>, expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>, site: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial)]
fn PlanPreludeResultCall(
    index: k::Term<Int>, arguments: k::Term<Arguments>, expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>, site: k::Term<Int>,
) -> k::Term<Plan> {
    let ok = Expected::Inferred(Child(site, 1));
    let err = Expected::Inferred(Child(site, 2));
    let inferred = Expected::PreludeEnum(Prelude::Result(), RefMembers::More(ok, RefMembers::More(err, RefMembers::End())));
    Pending::Variant(index, list::item(PlanPreludePayload(arguments, kequal::ite(index == 0, ok, err), scope, Child(site, 3))),
        inferred, expected, "call-argument-type")
}

#[k::function(partial)]
fn PlanPreludePayload(
    arguments: k::Term<Arguments>, ty: k::Term<TypeRef>, scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(total, internal)]
pub fn RejectEmptyPreludeCall(variant: k::Term<VariantSelection>) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanNamedVariant(
    variant: k::Term<VariantSelection>, source: k::Term<Initializers>, expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>, id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(total, internal)]
pub fn TagNamedVariant(record: k::Term<Plan>, index: k::Term<Int>, ty: k::Term<ValueType>) -> k::Term<Plan>;

#[k::function(total)]
fn PlanBareTupleConstructor(expected: k::Term<TypeRef>) -> k::Term<Plan>;

k::equations! {
    for PlanBareTupleConstructor;
    typed_data_context: (Expected::Fixed(_)) => Pending::Error("type-mismatch");
    #[k::equation(owise)]
    first_class_constructor_required: (_) => Pending::Unsupported();
}

k::equations! {
    for PlanUnitVariant;
    unit_value: (Selected::Known(index, Payload::Unit(), ty), expected, _) =>
        Pending::Variant(index, [], Expected::Fixed(ty), expected, "record-field-type");
    tuple_constructor_value: (Selected::Known(_, Payload::Tuple(_), _), expected, _) => PlanBareTupleConstructor(expected);
    option_none_value: (Selected::OptionNone(), expected, site) =>
        Pending::Variant(0, [], Expected::PreludeEnum(Prelude::Option(),
            RefMembers::More(Expected::Inferred(Child(site, 1)), RefMembers::End())), expected, "call-argument-type");
    option_some_value: (Selected::OptionSome(), _, _) => Pending::Unsupported();
    unspecialized_result_value: (Selected::ResultCase(_), _, _) => Pending::Unsupported();
    missing_unit_namespace: (Selected::MissingNamespace(name), _, _) => Pending::UnknownNamespace(name);
    unsupported_unit_path: (Selected::Unsupported(), _, _) => Pending::Unsupported();
    #[k::equation(owise)]
    unknown_unit_value: (_, _, _) => Pending::Error("unbound-name");
}

k::equations! {
    for PlanPreludeVariantCall;
    option_some_call: (Selected::OptionSome(), args, expected, scope, site) =>
        Pending::Variant(1, list::item(PlanPreludePayload(args, Expected::Inferred(Child(site, 1)), scope, Child(site, 2))),
            Expected::PreludeEnum(Prelude::Option(), RefMembers::More(Expected::Inferred(Child(site, 1)), RefMembers::End())),
            expected, "call-argument-type");
    result_call: (Selected::ResultCase(index), args, expected, scope, site) =>
        PlanPreludeResultCall(index, args, expected, scope, site);
    option_none_call: (Selected::OptionNone(), _, _, _, _) => Pending::Error("not-callable");
    #[k::equation(owise)]
    missing_prelude_call: (_, _, _, _, _) => Pending::Error("unbound-name");
}

k::equations! {
    for PlanPreludePayload;
    excess_prelude_arguments: (ActualArguments::More(_, _), _, _, _) => Pending::Error("call-argument-count");
    trailing_prelude_argument: (ActualArguments::Trailing(value), ty, scope, site) => PlanValue(value, ty, scope, site);
}

#[k::equation]
fn single_prelude_argument(
    value: SourceExpr, ty: TypeRef, scope: ValueScope, site: Int,
    k::term![PlanPreludePayload(value, ty, scope, site)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanValue(value, ty, scope, site)
}

k::equations! {
    for RejectEmptyPreludeCall;
    option_none_has_no_call: (Selected::OptionNone()) => Pending::Error("not-callable");
    option_some_needs_payload: (Selected::OptionSome()) => Pending::Error("call-argument-count");
    result_needs_payload: (Selected::ResultCase(_)) => Pending::Error("call-argument-count");
    #[k::equation(owise)]
    unknown_nullary_prelude_name: (_) => Pending::Error("unbound-name");
}

k::equations! {
    for PlanNamedVariant;
    named_value: (Selected::Known(index, Payload::Record(fields), ty), source, expected, scope, id) =>
        TagNamedVariant(ConstructRecord(fields,
            ReadInitializers(source, FieldTypes(fields, 0), InitializerState::Ready(map::empty())),
            expected, scope, id), index, ty);
    missing_record_namespace: (Selected::MissingNamespace(name), _, _, _, _) => Pending::UnknownNamespace(name);
    unsupported_named_path: (Selected::Unsupported(), _, _, _, _) => Pending::Unsupported();
    #[k::equation(owise)]
    unknown_named_variant: (_, _, _, _, _) => Pending::Error("unknown-record-constructor");
}

k::equations! {
    for TagNamedVariant;
    tag_record_payload: (Pending::Record(fields, _, expected), index, ty) =>
        Pending::Variant(index, fields, Expected::Fixed(ty), expected, "record-field-type");
    #[k::equation(owise)]
    invalid_record_payload: (plan, _, _) => plan;
}

#[k::function(partial, internal)]
pub fn PlanUnitVariantArm(
    variant: k::Term<VariantSelection>, body: k::Term<Body>, scrutinee: k::Term<TypeRef>,
    result: k::Term<BodyDestination>, visible: k::Term<Map<BindingName, Binding>>, id: k::Term<Int>, rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn PlanNamedVariantArm(
    variant: k::Term<VariantSelection>, pattern: k::Term<StructuredBindingPattern>, body: k::Term<Body>, scrutinee: k::Term<TypeRef>,
    result: k::Term<BodyDestination>, visible: k::Term<Map<BindingName, Binding>>, id: k::Term<Int>, rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn PlanTupleVariantArm(
    variant: k::Term<VariantSelection>, fields: k::Term<List<BindingPattern>>, body: k::Term<Body>,
    scrutinee: k::Term<TypeRef>, result: k::Term<BodyDestination>, scope: k::Term<crate::plan::Scope>,
    id: k::Term<Int>, rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn AssembleVariantArm(
    bound: k::Term<VariantBindings>, index: k::Term<Int>, ty: k::Term<TypeRef>, body: k::Term<Body>,
    scrutinee: k::Term<TypeRef>, result: k::Term<BodyDestination>, id: k::Term<Int>, rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

k::equations! {
    for PlanUnitVariantArm;
    unit_arm: (Selected::Known(index, Payload::Unit(), ty), body, scrutinee, result, visible, id, rest) =>
        PlannedArm::Variant(scrutinee, Expected::Fixed(ty), index, [], PlanBody(body, result, Lexical::Scope(visible, set::empty()), Child(id, 1)), rest);
    option_none_arm: (Selected::OptionNone(), body, scrutinee, result, visible, id, rest) =>
        PlannedArm::Variant(scrutinee,
            Expected::PreludeEnum(Prelude::Option(), RefMembers::More(Expected::Inferred(Child(id, 2)), RefMembers::End())), 0, [],
            PlanBody(body, result, Lexical::Scope(visible, set::empty()), Child(id, 1)), rest);
    missing_unit_pattern_namespace: (Selected::MissingNamespace(_), _, _, _, _, _, _) =>
        PlannedArm::Invalid("unknown-namespace");
    unsupported_unit_arm: (Selected::Unsupported(), _, _, _, _, _, _) => PlannedArm::Unsupported();
    #[k::equation(owise)]
    unknown_unit_pattern: (_, _, _, _, _, _, _) => PlannedArm::Invalid("unbound-name");
}

k::equations! {
    for PlanNamedVariantArm;
    named_arm: (Selected::Known(index, Payload::Record(fields), ty), pattern, body, scrutinee, result, visible, id, rest) =>
        AssembleVariantArm(BindRecordPattern(pattern, BoundFields::Ready(VariantFieldSlots(fields, 0, Child(id, 2)),
            set::empty(), [], Lexical::Scope(visible, set::empty()))),
            index, Expected::Fixed(ty), body, scrutinee, result, Child(id, 1), rest);
    missing_record_pattern_namespace: (Selected::MissingNamespace(_), _, _, _, _, _, _, _) =>
        PlannedArm::Invalid("unknown-namespace");
    unsupported_named_arm: (Selected::Unsupported(), _, _, _, _, _, _, _) => PlannedArm::Unsupported();
    #[k::equation(owise)]
    unknown_named_pattern: (_, _, _, _, _, _, _, _) => PlannedArm::Invalid("unknown-record-constructor");
}

k::equations! {
    for PlanTupleVariantArm;
    #[k::requires(list::size(fields) == list::size(VariantParameterTypes(members)))]
    tuple_arm: (Selected::Known(index, Payload::Tuple(members), ty), fields, body, scrutinee, result, scope, id, rest) =>
        AssembleVariantArm(BindTupleVariantFields(fields, Shape(members), 0, Child(id, 2),
            BoundFields::Positional([], scope)),
            index, Expected::Fixed(ty), body, scrutinee, result, Child(id, 1), rest);
    #[k::requires(list::size(fields) != list::size(VariantParameterTypes(members)))]
    wrong_tuple_arity: (Selected::Known(_, Payload::Tuple(members), _), fields, _, _, _, _, _, _) =>
        PlannedArm::Invalid("enum-payload-mismatch");
    option_some_tuple: (Selected::OptionSome(), [field], body, scrutinee, result, scope, id, rest) =>
        AssembleVariantArm(BindTupleVariantFields([field], RefMembers::More(Expected::Inferred(Child(id, 3)), RefMembers::End()),
            0, Child(id, 2), BoundFields::Positional([], scope)),
            1, Expected::PreludeEnum(Prelude::Option(), RefMembers::More(Expected::Inferred(Child(id, 3)), RefMembers::End())),
            body, scrutinee, result, Child(id, 1), rest);
    #[k::requires(list::size(fields) != 1)]
    wrong_option_some_arity: (Selected::OptionSome(), fields, _, _, _, _, _, _) => PlannedArm::Invalid("enum-payload-mismatch");
    result_tuple_arm: (Selected::ResultCase(index), [field], body, scrutinee, result, scope, id, rest) =>
        PlanResultTupleArm(index, field, body, scrutinee, result, scope, id, rest);
    #[k::requires(list::size(fields) != 1)]
    wrong_result_arity: (Selected::ResultCase(_), fields, _, _, _, _, _, _) => PlannedArm::Invalid("enum-payload-mismatch");
    missing_tuple_pattern_namespace: (Selected::MissingNamespace(_), _, _, _, _, _, _, _) =>
        PlannedArm::Invalid("unknown-namespace");
    missing_tuple_constructor: (Selected::Unknown(), _, _, _, _, _, _, _) => PlannedArm::Invalid("unbound-name");
    unit_is_not_tuple_constructor: (Selected::Known(_, Payload::Unit(), _), _, _, _, _, _, _, _) =>
        PlannedArm::Invalid("unbound-name");
    option_none_is_not_tuple: (Selected::OptionNone(), _, _, _, _, _, _, _) => PlannedArm::Invalid("unbound-name");
    #[k::equation(owise)]
    unsupported_tuple_arm: (_, _, _, _, _, _, _, _) => PlannedArm::Unsupported();
}

#[k::function(partial, internal)]
pub fn PlanResultTupleArm(
    index: k::Term<Int>, field: k::Term<BindingPattern>, body: k::Term<Body>, scrutinee: k::Term<TypeRef>,
    result: k::Term<BodyDestination>, scope: k::Term<crate::plan::Scope>, id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    let ok = Expected::Inferred(Child(id, 3));
    let err = Expected::Inferred(Child(id, 4));
    let fields = RefMembers::More(kequal::ite(index == 0, ok, err), RefMembers::End());
    let arguments = RefMembers::More(ok, RefMembers::More(err, RefMembers::End()));
    AssembleVariantArm(
        BindTupleVariantFields([field], fields, 0, Child(id, 2), BoundFields::Positional([], scope)),
        index, Expected::PreludeEnum(Prelude::Result(), arguments), body, scrutinee, result, Child(id, 1), rest)
}

k::equations! {
    for AssembleVariantArm;
    #[k::requires(map::size(pending) == 0)]
    all_named_fields: (BoundFields::Ready(pending, _, bindings, scope), index, ty, body, scrutinee, result, id, rest) =>
        AssembleVariantArm(BoundFields::Positional(bindings, scope), index, ty, body, scrutinee, result, id, rest);
    #[k::requires(map::size(pending) > 0)]
    missing_named_field: (BoundFields::Ready(pending, _, _, _), _, _, _, _, _, _, _) => PlannedArm::Invalid("missing-record-field");
    positional_fields: (BoundFields::Positional(bindings, scope), index, ty, body, scrutinee, result, id, rest) =>
        PlannedArm::Variant(scrutinee, ty, index, bindings, PlanBody(body, result, scope, id), rest);
    invalid_named_field: (BoundFields::Error(reason), _, _, _, _, _, _, _) => PlannedArm::Invalid(reason);
    unsupported_field_pattern: (BoundFields::Unsupported(), _, _, _, _, _, _, _) => PlannedArm::Unsupported();
}

#[k::function(partial, internal)]
pub fn TuplePatternFields(fields: k::Term<PatternArguments>) -> k::Term<List<BindingPattern>>;

k::equations! {
    for TuplePatternFields;
    more_tuple_fields: (PatternArgumentList::MorePatternArguments(field, rest)) =>
        list::concat(list::item(field), TuplePatternFields(rest));
    trailing_tuple_field: (PatternArgumentList::TrailingPatternArgument(field)) => list::item(field);
}

#[k::equation]
fn last_tuple_field(
    field: BindingPattern,
    k::term![TuplePatternFields(field)]: k::Term<List>,
) -> k::Term<List> {
    list::item(field)
}

#[k::function(partial, internal)]
pub fn BindTupleVariantFields(
    fields: k::Term<List<BindingPattern>>, types: k::Term<TypeRefs>, index: k::Term<Int>,
    slot: k::Term<Int>, state: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

#[k::function(partial, internal)]
pub fn BindVariantField(
    field: k::Term<BindingPattern>, ty: k::Term<TypeRef>, index: k::Term<Int>,
    slot: k::Term<Int>, state: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindTupleVariantFields;
    next_tuple_field: ([field, rest @ ..], RefMembers::More(ty, types),
            index, slot, state @ BoundFields::Positional(_, _)) =>
        BindTupleVariantFields(rest, types, index + 1, Child(slot, 2), BindVariantField(field, ty, index, slot, state));
    all_tuple_fields: ([], RefMembers::End(), _, _, state @ BoundFields::Positional(_, _)) =>
        state;
    prior_tuple_error: (_, _, _, _, BoundFields::Error(reason)) => BoundFields::Error(reason);
    prior_unsupported_tuple_field: (_, _, _, _, BoundFields::Unsupported()) => BoundFields::Unsupported();
}

#[k::equation]
#[k::requires(string::eq(IdentifierText(name), "_"))]
fn ignore_variant_field(
    name: SourceIdentifier, state: VariantBindings,
    k::term![BindVariantField(name, _, _, _, state)]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    state
}

#[k::equation]
#[k::requires(string::ne(IdentifierText(name), "_"))]
#[k::requires(!set::contains(IdentifierText(name), declared))]
fn bind_variant_field_name(
    name: SourceIdentifier, ty: TypeRef, index: Int, slot: Int, bindings: List, visible: Map, declared: Set,
    k::term![BindVariantField(name, ty, index, slot, BoundFields::Positional(bindings, Lexical::Scope(visible, declared)))]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BoundFields::Positional(list::concat(bindings, list::item(FieldSlot::Field(index, slot, ty))),
        Lexical::Scope(
            map::update(visible, IdentifierText(name), BoundName::Bound(BindingPlace::Local(slot), ty, false)),
            set::union(declared, set::item(IdentifierText(name))),
        ))
}

#[k::equation]
#[k::requires(string::ne(IdentifierText(name), "_"))]
#[k::requires(set::contains(IdentifierText(name), declared))]
fn reject_duplicate_variant_field_name(
    name: SourceIdentifier, declared: Set,
    k::term![BindVariantField(name, _, _, _, BoundFields::Positional(_, Lexical::Scope(_, declared)))]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BoundFields::Error("duplicate-local")
}

k::equations! {
    for BindVariantField;
    #[k::equation(owise)]
    unsupported_variant_field_pattern: (_, _, _, _, _) => BoundFields::Unsupported();
}

#[k::function(partial, internal)]
pub fn VariantFieldSlots(
    fields: k::Term<List<RecordField>>, index: k::Term<Int>, slot: k::Term<Int>,
) -> k::Term<Map<string::String, PlannedVariantBinding>>;

#[k::function(total, internal)]
pub fn AddVariantFieldSlot(
    field: k::Term<RecordField>, index: k::Term<Int>, slot: k::Term<Int>,
    rest: k::Term<Map<string::String, PlannedVariantBinding>>,
) -> k::Term<Map<string::String, PlannedVariantBinding>>;

k::equations! {
    for VariantFieldSlots;
    #[k::requires(index < list::size(fields))]
    next_field: (fields, index, slot) =>
        AddVariantFieldSlot(list::get(fields, index), index, slot, VariantFieldSlots(fields, index + 1, Child(slot, 2)));
    #[k::requires(index == list::size(fields))]
    end_fields: (fields, index, _) => map::empty();
}

k::equations! {
    for AddVariantFieldSlot;
    field_slot: (Field::Named(name, ty), index, slot, rest) => map::update(rest, name, FieldSlot::Field(index, slot, Expected::Fixed(ty)));
}

#[k::function(partial, internal)]
pub fn BindRecordPattern(pattern: k::Term<StructuredBindingPattern>, state: k::Term<VariantBindings>) -> k::Term<VariantBindings>;

k::equations! {
    for BindRecordPattern;
    record_pattern_fields: (Structure::RecordPattern(_, fields), state) => BindFields(fields, state);
    empty_record_pattern: (Structure::EmptyRecordPattern(_), state) => state;
}

#[k::function(partial, internal)]
pub fn BindFields(fields: k::Term<PatternFields>, state: k::Term<VariantBindings>) -> k::Term<VariantBindings>;

#[k::function(partial, internal)]
pub fn BindField(field: k::Term<PatternField>, state: k::Term<VariantBindings>) -> k::Term<VariantBindings>;

#[k::function(partial, internal)]
pub fn BindLabeledField(
    label: k::Term<string::String>, pattern: k::Term<BindingPattern>, state: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

#[k::function(partial, internal)]
pub fn ConsumeLabeledField(
    field: k::Term<PlannedVariantBinding>, label: k::Term<string::String>,
    pattern: k::Term<BindingPattern>, state: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

#[k::function(partial, internal)]
pub fn ContinueRecordPattern(
    pending: k::Term<Map<string::String, PlannedVariantBinding>>, seen: k::Term<Set<string::String>>,
    bound: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindFields;
    next_binding: (PatternFieldList::MorePatternFields(field, rest), state) => BindFields(rest, BindField(field, state));
    trailing_binding: (PatternFieldList::TrailingPatternField(field), state) => BindField(field, state);
}

#[k::equation]
fn last_binding(
    field: PatternField, state: VariantBindings,
    k::term![BindFields(field, state)]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BindField(field, state)
}

k::equations! {
    for BindField;
    bind_shorthand: (SourceField::FieldShorthand(name), state @ BoundFields::Ready(_, _, _, _)) =>
        BindLabeledField(IdentifierText(name), name, state);
    bind_explicit_pattern: (SourceField::FieldPattern(name, pattern), state @ BoundFields::Ready(_, _, _, _)) =>
        BindLabeledField(IdentifierText(name), pattern, state);
    earlier_field_error: (_, BoundFields::Error(reason)) => BoundFields::Error(reason);
    earlier_unsupported_field: (_, BoundFields::Unsupported()) => BoundFields::Unsupported();
}

k::equations! {
    for BindLabeledField;
    #[k::requires(set::contains(label, seen))]
    repeated_label: (label, _, BoundFields::Ready(_, seen, _, _)) => BoundFields::Error("duplicate-record-field");
    #[k::requires(!set::contains(label, seen))]
    #[k::requires(map::in_keys(label, pending))]
    known_label: (label, pattern, state @ BoundFields::Ready(pending, seen, _, _)) =>
        ConsumeLabeledField(map::get(pending, label), label, pattern, state);
    #[k::requires(!set::contains(label, seen))]
    #[k::requires(!map::in_keys(label, pending))]
    unknown_label: (label, _, BoundFields::Ready(pending, seen, _, _)) => BoundFields::Error("unknown-record-field");
}

k::equations! {
    for ConsumeLabeledField;
    matched_field: (FieldSlot::Field(index, slot, ty), label, pattern, BoundFields::Ready(pending, seen, bindings, scope)) =>
        ContinueRecordPattern(map::remove(pending, label), set::union(seen, set::item(label)),
            BindVariantField(pattern, ty, index, slot, BoundFields::Positional(bindings, scope)));
}

k::equations! {
    for ContinueRecordPattern;
    consumed_field: (pending, seen, BoundFields::Positional(bindings, scope)) => BoundFields::Ready(pending, seen, bindings, scope);
    #[k::equation(owise)]
    prior_field_failure: (_, _, state) => state;
}


// Match each nested constructor against the declared payload type. Its field
// slots stay branch-local, but the names enter the enclosing arm's scope.
#[k::equation]
fn bind_nested_unit(
    name: starstream_syntax::QualifiedName, ty: TypeRef, field: Int, slot: Int,
    bindings: List, visible: Map, declared: Set,
    k::term![BindVariantField(name, ty, field, slot, BoundFields::Positional(bindings, Lexical::Scope(visible, declared)))]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BindNestedVariant(SelectVariant(name, visible), Nested::Unit(), ty, field, slot, bindings, Lexical::Scope(visible, declared))
}

#[k::equation]
fn bind_nested_payload(
    pattern: StructuredBindingPattern, ty: TypeRef, field: Int, slot: Int,
    bindings: List, visible: Map, declared: Set,
    k::term![BindVariantField(pattern, ty, field, slot, BoundFields::Positional(bindings, Lexical::Scope(visible, declared)))]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BindNestedPayload(pattern, ty, field, slot, bindings, Lexical::Scope(visible, declared), visible)
}

k::sorts! { NestedPattern; }

#[k::constructors(sort = NestedPattern, result = k::KResult, internal)]
pub enum Nested {
    #[k::syntax("#unitNestedPattern")]
    Unit(),
    #[k::syntax("#tupleNestedPattern({fields})")]
    Tuple { fields: List<BindingPattern> },
    #[k::syntax("#recordNestedPattern({pattern})")]
    Record { pattern: StructuredBindingPattern },
}

#[k::function(partial)]
fn BindNestedPayload(
    pattern: k::Term<StructuredBindingPattern>, ty: k::Term<TypeRef>, field: k::Term<Int>, slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>, scope: k::Term<crate::plan::Scope>,
    visible: k::Term<Map<BindingName, Binding>>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindNestedPayload;
    nested_tuple: (Structure::NamedTuplePattern(name, fields), ty, field, slot, bindings, scope, visible) =>
        BindNestedVariant(SelectVariant(name, visible), Nested::Tuple(TuplePatternFields(fields)), ty, field, slot, bindings, scope);
    nested_empty_tuple: (Structure::EmptyNamedTuplePattern(name), ty, field, slot, bindings, scope, visible) =>
        BindNestedVariant(SelectVariant(name, visible), Nested::Tuple([]), ty, field, slot, bindings, scope);
    nested_record: (Structure::RecordPattern(name, fields), ty, field, slot, bindings, scope, visible) =>
        BindNestedVariant(SelectVariant(name, visible), Nested::Record(Structure::RecordPattern(name, fields)), ty, field, slot, bindings, scope);
    nested_empty_record: (Structure::EmptyRecordPattern(name), ty, field, slot, bindings, scope, visible) =>
        BindNestedVariant(SelectVariant(name, visible), Nested::Record(Structure::EmptyRecordPattern(name)), ty, field, slot, bindings, scope);
    #[k::equation(owise)]
    unsupported_nested_payload: (_, _, _, _, _, _, _) => BoundFields::Unsupported();
}

#[k::function(partial)]
fn BindNestedVariant(
    selected: k::Term<VariantSelection>, pattern: k::Term<NestedPattern>, ty: k::Term<TypeRef>,
    field: k::Term<Int>, slot: k::Term<Int>, bindings: k::Term<List<PlannedVariantBinding>>,
    scope: k::Term<crate::plan::Scope>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindNestedVariant;
    #[k::requires(kequal::eq(StructuralType(actual), StructuralType(expected)))]
    match_nested_enum: (Selected::Known(tag, payload, actual), pattern,
            Expected::Fixed(expected @ AggregateType::Enum(_, variants)), field, slot, bindings, scope) =>
        FinishNestedFields(BindNestedFields(pattern, payload, slot, scope), field, Expected::Fixed(expected), tag,
            list::size(variants), bindings);
    #[k::requires(!kequal::eq(StructuralType(actual), StructuralType(expected)))]
    wrong_nested_enum: (Selected::Known(_, _, actual), _, Expected::Fixed(expected), _, _, _, _) =>
        BoundFields::Error("enum-scrutinee-mismatch");
    unknown_nested_namespace: (Selected::MissingNamespace(_), _, _, _, _, _, _) => BoundFields::Error("unknown-namespace");
    unknown_nested_constructor: (Selected::Unknown(), _, _, _, _, _, _) => BoundFields::Error("unbound-name");
    #[k::equation(owise)]
    unsupported_nested_enum: (_, _, _, _, _, _, _) => BoundFields::Unsupported();
}

#[k::function(partial)]
fn BindNestedFields(
    pattern: k::Term<NestedPattern>, payload: k::Term<VariantPayload>, slot: k::Term<Int>,
    scope: k::Term<crate::plan::Scope>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindNestedFields;
    nested_unit_fields: (Nested::Unit(), Payload::Unit(), _, scope) => BoundFields::Positional([], scope);
    #[k::requires(list::size(fields) == list::size(VariantParameterTypes(members)))]
    nested_tuple_fields: (Nested::Tuple(fields), Payload::Tuple(members), slot, scope) =>
        BindTupleVariantFields(fields, Shape(members), 0, Child(slot, 1), BoundFields::Positional([], scope));
    nested_record_fields: (Nested::Record(fields), Payload::Record(members), slot, scope) =>
        BindRecordPattern(fields, BoundFields::Ready(VariantFieldSlots(members, 0, Child(slot, 1)), set::empty(), [], scope));
    #[k::equation(owise)]
    wrong_nested_fields: (_, _, _, _) => BoundFields::Error("enum-payload-mismatch");
}

#[k::function(partial)]
fn FinishNestedFields(
    state: k::Term<VariantBindings>, field: k::Term<Int>, ty: k::Term<TypeRef>,
    tag: k::Term<Int>, count: k::Term<Int>, bindings: k::Term<List<PlannedVariantBinding>>,
) -> k::Term<VariantBindings>;

k::equations! {
    for FinishNestedFields;
    bound_nested_fields: (BoundFields::Positional(children, scope), field, ty, tag, count, bindings) =>
        BoundFields::Positional(list::concat(bindings, list::item(FieldSlot::Nested(field, ty, tag, count, children))), scope);
    #[k::requires(map::size(pending) == 0)]
    nested_named_fields: (BoundFields::Ready(pending, _, children, scope), field, ty, tag, count, bindings) =>
        FinishNestedFields(BoundFields::Positional(children, scope), field, ty, tag, count, bindings);
    #[k::requires(map::size(pending) > 0)]
    remaining_nested_fields: (BoundFields::Ready(pending, _, _, _), _, _, _, _, _) =>
        BoundFields::Error("missing-record-field");
    nested_field_error: (BoundFields::Error(reason), _, _, _, _, _) => BoundFields::Error(reason);
    no_nested_fields: (BoundFields::Unsupported(), _, _, _, _, _) => BoundFields::Unsupported();
}

#[k::function(total, internal)]
pub fn HasNestedField(bindings: k::Term<List<PlannedVariantBinding>>) -> k::Term<k::builtin::Bool>;

k::equations! {
    for HasNestedField;
    nested_field: ([FieldSlot::Nested(_, _, _, _, _), _rest @ ..]) => true;
    next_simple_field: ([FieldSlot::Field(_, _, _), rest @ ..]) => HasNestedField(rest);
    no_fields: ([]) => false;
}
