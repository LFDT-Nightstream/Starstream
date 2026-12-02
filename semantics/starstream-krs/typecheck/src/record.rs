//! Check named record construction and order the checked fields for lowering.

use crate::invoke::{FindBinding, NamespaceMember};
use crate::names::IdentifierText;
use crate::plan::{ValueBindings, ValueScope, Binding, BindingName, BindingPlace, BoundName, Child, Pending, Plan, PlanValue, Qualified};
use crate::types::{Equate, Expected, Solution, Solved, TypeRef, Types, Walk};
use k::builtin::{Int, List, Map, list, map, string};
use starstream_syntax::aggregate::{FieldInitializer, Initializer, InitializerList, Initializers};
use starstream_syntax::{Scope, ScopedName, SourceExpr, SourceIdentifier};
use starstream_typed_ast::aggregate::{Field, RecordField};
use starstream_typed_ast::value_type::{AggregateType, ValueType};

k::sorts! { RecordInitializers; RecordSelection; }

#[k::constructors(sort = RecordSelection, result = k::KResult, internal)]
pub enum SelectedField {
    #[k::syntax("#selectedRecordField({index}, {ty})")]
    Found { index: Int, ty: ValueType },
    #[k::syntax("#invalidRecordField({reason})")]
    Invalid { reason: string::String },
}

#[k::function(partial, internal)]
pub fn SelectRecordField(owner: k::Term<TypeRef>, name: k::Term<string::String>) -> k::Term<RecordSelection>;

#[k::function(partial, internal)]
pub fn FindRecordField(
    fields: k::Term<List<RecordField>>, name: k::Term<string::String>, index: k::Term<Int>,
) -> k::Term<RecordSelection>;

#[k::function(partial, internal)]
pub fn CheckRecordField(
    owner: k::Term<TypeRef>, name: k::Term<string::String>, expected: k::Term<TypeRef>, solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn ConstrainRecordField(
    field: k::Term<RecordSelection>, expected: k::Term<TypeRef>, solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for SelectRecordField;
    record_layout: (Expected::Fixed(AggregateType::Record(fields)), name) => FindRecordField(fields, name, 0);
    #[k::equation(owise)]
    field_requires_record: (_, _) => SelectedField::Invalid("field-access-requires-record");
}

k::equations! {
    for FindRecordField;
    #[k::requires(string::eq(candidate, name))]
    selected_record_field: ([Field::Named(candidate, ty), ..], name, index) => SelectedField::Found(index, ty);
    #[k::requires(string::ne(candidate, name))]
    next_record_field: ([Field::Named(candidate, _), rest @ ..], name, index) => FindRecordField(rest, name, index + 1);
    no_record_field: ([], _, _) => SelectedField::Invalid("field-access-unknown-field");
}

k::equations! {
    for CheckRecordField;
    receiver_plan_error: (_, _, _, Solved::Error(reason, progress)) => Solved::Error(reason, progress);
    check_receiver_field: (owner, name, expected, Solved::Yes(Types::Substitution(bindings, integers), used)) =>
        ConstrainRecordField(SelectRecordField(Walk(owner, bindings), name), expected,
            Solved::Yes(Types::Substitution(bindings, integers), used));
}

k::equations! {
    for ConstrainRecordField;
    selected_field_constraint: (SelectedField::Found(_, ty), expected, solution) => Equate(Expected::Fixed(ty), expected, solution);
    field_selection_error: (SelectedField::Invalid(reason), _, solution) => crate::plan::WithError(solution, reason);
}

#[k::constructors(sort = RecordInitializers, result = k::KResult, internal)]
pub enum InitializerState {
    #[k::syntax("#recordInitializers({values})")]
    Ready { values: Map<string::String, SourceExpr> },
    #[k::syntax("#recordInitializerError({reason})")]
    Error { reason: string::String },
}

#[k::function(partial, internal)]
pub fn PlanRecord(
    name: k::Term<ScopedName>, source: k::Term<Initializers>, expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>, id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanEmptyRecord(name: k::Term<ScopedName>, expected: k::Term<TypeRef>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<Plan>;

#[k::equation]
fn named_record_literal(
    name: SourceIdentifier, source: Initializers, expected: TypeRef, scope: ValueScope, id: Int,
    k::term![PlanRecord(name, source, expected, scope, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanRecordOf(FindBinding(ValueBindings(scope), Qualified::Type(IdentifierText(name))), source, expected, scope, id)
}

#[k::equation]
fn named_empty_record(
    name: SourceIdentifier, expected: TypeRef, scope: Map,
    k::term![PlanEmptyRecord(name, expected, scope)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanEmptyRecordOf(FindBinding(scope, Qualified::Type(IdentifierText(name))), expected)
}

#[k::equation]
#[k::requires(map::in_keys(Qualified::Namespace(IdentifierText(namespace)), ValueBindings(scope)))]
fn namespace_record_literal(
    namespace: SourceIdentifier, name: SourceIdentifier, source: Initializers, expected: TypeRef, scope: ValueScope, id: Int,
    k::term![PlanRecord(Scope::Qualified(namespace, name), source, expected, scope, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanRecordOf(NamespaceMember(map::get(ValueBindings(scope), Qualified::Namespace(IdentifierText(namespace))),
        Qualified::Type(IdentifierText(name))), source, expected, scope, id)
}

#[k::equation]
#[k::requires(map::in_keys(Qualified::Namespace(IdentifierText(namespace)), scope))]
fn namespace_empty_record(
    namespace: SourceIdentifier, name: SourceIdentifier, expected: TypeRef, scope: Map,
    k::term![PlanEmptyRecord(Scope::Qualified(namespace, name), expected, scope)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanEmptyRecordOf(NamespaceMember(map::get(scope, Qualified::Namespace(IdentifierText(namespace))),
        Qualified::Type(IdentifierText(name))), expected)
}

k::equations! {
    for PlanRecord;
    #[k::requires(!map::in_keys(Qualified::Namespace(IdentifierText(owner)), ValueBindings(scope)))]
    named_variant: (Scope::Qualified(owner, member), source, expected, scope, id) =>
        crate::variants::PlanNamedVariant(
            crate::variants::SelectVariant(Scope::Qualified(owner, member), ValueBindings(scope)), source, expected, scope, id);
    #[k::equation(owise)]
    qualified_record: (_, _, _, _, _) => Pending::Unsupported();
}

k::equations! {
    for PlanEmptyRecord;
    #[k::equation(owise)]
    qualified_empty_record: (_, _, _) => Pending::Unsupported();
}

#[k::function(partial, internal)]
pub fn PlanRecordOf(
    binding: k::Term<Binding>, source: k::Term<Initializers>, expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>, id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanRecordOf;
    record_literal: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::Record(fields)), _), source, expected, scope, id) =>
        ConstructRecord(fields, ReadInitializers(source, FieldTypes(fields, 0), InitializerState::Ready(map::empty())), expected, scope, id);
    #[k::equation(owise)]
    unknown_record: (_, _, _, _, _) => Pending::Error("unknown-record-constructor");
}

#[k::function(partial, internal)]
pub fn PlanEmptyRecordOf(binding: k::Term<Binding>, expected: k::Term<TypeRef>) -> k::Term<Plan>;

k::equations! {
    for PlanEmptyRecordOf;
    empty_literal: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::Record([])), _), expected) =>
        Pending::Record([], AggregateType::Record([]), expected);
    #[k::requires(list::size(fields) > 0)]
    missing_fields: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(AggregateType::Record(fields)), _), _) =>
        Pending::Error("missing-record-field");
    #[k::equation(owise)]
    unknown_empty_record: (_, _) => Pending::Error("unknown-record-constructor");
}

#[k::function(partial, internal)]
pub fn FieldTypes(fields: k::Term<List<RecordField>>, index: k::Term<Int>) -> k::Term<Map<string::String, ValueType>>;

#[k::function(total, internal)]
pub fn AddFieldType(field: k::Term<RecordField>, types: k::Term<Map<string::String, ValueType>>) -> k::Term<Map<string::String, ValueType>>;

k::equations! {
    for FieldTypes;
    #[k::requires(index < list::size(fields))]
    next_type: (fields, index) => AddFieldType(list::get(fields, index), FieldTypes(fields, index + 1));
    #[k::requires(index == list::size(fields))]
    all_types: (fields, index) => map::empty();
}

k::equations! {
    for AddFieldType;
    named_type: (Field::Named(name, ty), types) => map::update(types, name, ty);
}

#[k::function(partial, internal)]
pub fn ReadInitializers(source: k::Term<Initializers>, fields: k::Term<Map<string::String, ValueType>>, state: k::Term<RecordInitializers>) -> k::Term<RecordInitializers>;

#[k::function(total, internal)]
pub fn AddInitializer(source: k::Term<Initializer>, fields: k::Term<Map<string::String, ValueType>>, state: k::Term<RecordInitializers>) -> k::Term<RecordInitializers>;

k::equations! {
    for ReadInitializers;
    another_initializer: (InitializerList::InitializersMore(field, rest), fields, state) =>
        ReadInitializers(rest, fields, AddInitializer(field, fields, state));
    trailing_initializer: (InitializerList::InitializerTrailing(field), fields, state) => AddInitializer(field, fields, state);
}

#[k::equation]
fn last_initializer(
    field: Initializer, fields: Map, state: RecordInitializers,
    k::term![ReadInitializers(field, fields, state)]: k::Term<RecordInitializers>,
) -> k::Term<RecordInitializers> {
    AddInitializer(field, fields, state)
}

k::equations! {
    for AddInitializer;
    prior_error: (_, _, InitializerState::Error(reason)) => InitializerState::Error(reason);
    #[k::requires(map::in_keys(IdentifierText(name), values))]
    duplicate_initializer: (FieldInitializer::Initializer(name, _), _, InitializerState::Ready(values)) =>
        InitializerState::Error("duplicate-record-initializer");
    #[k::requires(!map::in_keys(IdentifierText(name), values) && !map::in_keys(IdentifierText(name), fields))]
    unknown_field: (FieldInitializer::Initializer(name, _), fields, InitializerState::Ready(values)) =>
        InitializerState::Error("unknown-record-field");
    #[k::requires(map::in_keys(IdentifierText(name), fields) && !map::in_keys(IdentifierText(name), values))]
    field_initializer: (FieldInitializer::Initializer(name, value), fields, InitializerState::Ready(values)) =>
        InitializerState::Ready(map::update(values, IdentifierText(name), value));
}

#[k::function(partial, internal)]
pub fn ConstructRecord(
    fields: k::Term<List<RecordField>>, state: k::Term<RecordInitializers>, expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>, id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for ConstructRecord;
    bad_initializers: (_, InitializerState::Error(reason), _, _, _) => Pending::Error(reason);
    #[k::requires(map::size(values) != list::size(fields))]
    missing_initializers: (fields, InitializerState::Ready(values), _, _, _) => Pending::Error("missing-record-field");
    #[k::requires(map::size(values) == list::size(fields))]
    complete_literal: (fields, InitializerState::Ready(values), expected, scope, id) =>
        Pending::Record(PlanRecordFields(fields, 0, values, scope, id), AggregateType::Record(fields), expected);
}

#[k::function(partial, internal)]
pub fn PlanRecordFields(
    fields: k::Term<List<RecordField>>, index: k::Term<Int>, values: k::Term<Map<string::String, SourceExpr>>,
    scope: k::Term<ValueScope>, id: k::Term<Int>,
) -> k::Term<List<Plan>>;

#[k::function(partial, internal)]
pub fn PlanRecordField(
    field: k::Term<RecordField>, values: k::Term<Map<string::String, SourceExpr>>,
    scope: k::Term<ValueScope>, id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanRecordFields;
    #[k::requires(index < list::size(fields))]
    next_field: (fields, index, values, scope, id) => list::concat(
        list::item(PlanRecordField(list::get(fields, index), values, scope, Child(id, index + 1))),
        PlanRecordFields(fields, index + 1, values, scope, id));
    #[k::requires(index == list::size(fields))]
    all_fields: (fields, index, _, _, _) => [];
}

k::equations! {
    for PlanRecordField;
    checked_field_plan: (Field::Named(name, ty), values, scope, id) =>
        PlanValue(map::get(values, name), Expected::Fixed(ty), scope, id);
}
