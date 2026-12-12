//! Check named record construction and order the checked fields for lowering.

use crate::control::{ArmPlan, PlannedArm};
use crate::invoke::{FindBinding, NamespaceMember};
use crate::names::IdentifierText;
use crate::plan::{
    Binding, BindingName, BindingPlace, BoundName, Child, Pending, Place, Plan, PlanValue,
    Qualified, ValueBindings, ValueScope,
};
use crate::product::{
    ApplyBindingSteps, BindingState, BindingStep, ExtractProductTests, PatternContext,
    PatternMutable, PatternPublic, PatternState, PlanBoundBody, ProductTest, ProductTests,
};
use crate::product_coverage::{Coverage, ProductCoverage, Region, SubtractProductTests};
use crate::types::{
    Equate, Expected, RecordFieldLayout, Solution, Solved, SourceRecordField,
    SourceRecordFieldName, SourceRecordFieldType, TypeRef, Types, Walk,
};
use crate::variants::{
    BoundFields, FieldPatternChecks, FieldSlot, PlannedVariantBinding, VariantBindings,
};
use k::builtin::{Bool, Int, List, Map, list, map, set, string};
use starstream_syntax::aggregate::{FieldInitializer, Initializer, InitializerList, Initializers};
use starstream_syntax::{Scope, ScopedName, SourceExpr, SourceIdentifier};
use starstream_typed_ast::aggregate::{Field, RecordField};
use starstream_typed_ast::value_type::{AggregateType, ValueType};

k::sorts! { RecordInitializers; RecordSelection; }

#[k::constructors(sort = RecordSelection, result = k::KResult, internal)]
pub enum SelectedField {
    #[k::syntax("#selectedRecordField({index}, {ty})")]
    Found { index: Int, ty: TypeRef },
    #[k::syntax("#invalidRecordField({reason})")]
    Invalid { reason: string::String },
}

#[k::function(total, internal)]
pub fn SelectRecordField(
    owner: k::Term<TypeRef>,
    name: k::Term<string::String>,
) -> k::Term<RecordSelection>;

#[k::function(total, internal)]
pub fn FindRecordField(
    fields: k::Term<List<SourceRecordField>>,
    name: k::Term<string::String>,
    index: k::Term<Int>,
) -> k::Term<RecordSelection>;

#[k::function(total)]
fn SelectNamedField(
    matches: k::Term<Bool>,
    field: k::Term<SourceRecordField>,
    rest: k::Term<List<SourceRecordField>>,
    name: k::Term<string::String>,
    index: k::Term<Int>,
) -> k::Term<RecordSelection>;

#[k::function(partial, internal)]
pub fn CheckRecordField(
    owner: k::Term<TypeRef>,
    name: k::Term<string::String>,
    expected: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn ConstrainRecordField(
    field: k::Term<RecordSelection>,
    expected: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for SelectRecordField;
    record_layout: (Expected::Fixed(AggregateType::Record(fields)), name) => FindRecordField(fields, name, 0);
    named_record_layout: (Expected::NamedRecord(_, fields), name) => FindRecordField(fields, name, 0);
    #[k::equation(owise)]
    field_requires_record: (_, _) => SelectedField::Invalid("field-access-requires-record");
}

k::equations! {
    for FindRecordField;
    match_record_field_name: ([field, rest @ ..], name, index) =>
        SelectNamedField(string::eq(SourceRecordFieldName(field), name), field, rest, name, index);
    no_record_field: ([], _, _) => SelectedField::Invalid("field-access-unknown-field");
}

k::equations! {
    for SelectNamedField;
    selected_record_field: (true, field, _, _, index) => SelectedField::Found(index, SourceRecordFieldType(field));
    next_record_field: (false, _, rest, name, index) => FindRecordField(rest, name, index + 1);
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
    selected_field_constraint: (SelectedField::Found(_, ty), expected, solution) => Equate(ty, expected, solution);
    field_selection_error: (SelectedField::Invalid(reason), _, solution) => crate::plan::WithError(solution, reason);
}

#[k::constructors(sort = RecordInitializers, result = k::KResult, internal)]
pub enum InitializerState {
    #[k::syntax("#recordInitializers({values})")]
    Ready {
        values: Map<string::String, SourceExpr>,
    },
    #[k::syntax("#recordInitializerError({reason})")]
    Error { reason: string::String },
}

#[k::function(partial, internal)]
pub fn PlanRecord(
    name: k::Term<ScopedName>,
    source: k::Term<Initializers>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanEmptyRecord(
    name: k::Term<ScopedName>,
    expected: k::Term<TypeRef>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Plan>;

#[k::equation]
fn named_record_literal(
    name: SourceIdentifier,
    source: Initializers,
    expected: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanRecord(name, source, expected, scope, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanRecordOf(
        FindBinding(ValueBindings(scope), Qualified::Type(IdentifierText(name))),
        source,
        expected,
        scope,
        id,
    )
}

#[k::equation]
fn named_empty_record(
    name: SourceIdentifier,
    expected: TypeRef,
    scope: Map,
    k::term![PlanEmptyRecord(name, expected, scope)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanEmptyRecordOf(
        FindBinding(scope, Qualified::Type(IdentifierText(name))),
        expected,
    )
}

#[k::equation]
#[k::requires(crate::invoke::HasBinding(
    ValueBindings(scope),
    Qualified::Namespace(IdentifierText(namespace))
))]
fn namespace_record_literal(
    namespace: SourceIdentifier,
    name: SourceIdentifier,
    source: Initializers,
    expected: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanRecord(
        Scope::Qualified(namespace, name),
        source,
        expected,
        scope,
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanRecordOf(
        NamespaceMember(
            FindBinding(
                ValueBindings(scope),
                Qualified::Namespace(IdentifierText(namespace)),
            ),
            Qualified::Type(IdentifierText(name)),
        ),
        source,
        expected,
        scope,
        id,
    )
}

#[k::equation]
fn nested_named_variant(
    owner: SourceIdentifier,
    rest: starstream_syntax::QualifiedName,
    source: Initializers,
    expected: TypeRef,
    scope: ValueScope,
    id: Int,
    k::term![PlanRecord(
        Scope::Qualified(owner, rest),
        source,
        expected,
        scope,
        id
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    crate::variants::PlanNamedVariant(
        crate::variants::SelectVariant(Scope::Qualified(owner, rest), ValueBindings(scope)),
        source,
        expected,
        scope,
        id,
    )
}

#[k::equation]
#[k::requires(crate::invoke::HasBinding(scope, Qualified::Namespace(IdentifierText(namespace))))]
fn namespace_empty_record(
    namespace: SourceIdentifier,
    name: SourceIdentifier,
    expected: TypeRef,
    scope: Map,
    k::term![PlanEmptyRecord(
        Scope::Qualified(namespace, name),
        expected,
        scope
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanEmptyRecordOf(
        NamespaceMember(
            FindBinding(scope, Qualified::Namespace(IdentifierText(namespace))),
            Qualified::Type(IdentifierText(name)),
        ),
        expected,
    )
}

#[k::equation]
#[k::requires(!crate::invoke::HasBinding(scope, Qualified::Namespace(IdentifierText(owner))))]
#[k::requires(crate::qualified::OwnsNamespace(IdentifierText(owner), scope))]
fn local_empty_named_variant(
    owner: SourceIdentifier,
    name: SourceIdentifier,
    expected: TypeRef,
    scope: Map,
    k::term![PlanEmptyRecord(
        Scope::Qualified(owner, name),
        expected,
        scope
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    crate::variants::PlanEmptyNamedVariant(
        crate::variants::SelectVariant(Scope::Qualified(owner, name), scope),
        expected,
    )
}

#[k::equation]
#[k::requires(!crate::invoke::HasBinding(scope, Qualified::Namespace(IdentifierText(owner))))]
#[k::requires(!crate::qualified::OwnsNamespace(IdentifierText(owner), scope))]
fn unknown_empty_record_namespace(
    owner: SourceIdentifier,
    name: SourceIdentifier,
    expected: TypeRef,
    scope: Map,
    k::term![PlanEmptyRecord(
        Scope::Qualified(owner, name),
        expected,
        scope
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    Pending::UnknownNamespace(IdentifierText(owner))
}

#[k::equation]
fn nested_empty_named_variant(
    owner: SourceIdentifier,
    rest: starstream_syntax::QualifiedName,
    expected: TypeRef,
    scope: Map,
    k::term![PlanEmptyRecord(
        Scope::Qualified(owner, rest),
        expected,
        scope
    )]: k::Term<Plan>,
) -> k::Term<Plan> {
    crate::variants::PlanEmptyNamedVariant(
        crate::variants::SelectVariant(Scope::Qualified(owner, rest), scope),
        expected,
    )
}

k::equations! {
    for PlanRecord;
    #[k::requires(!crate::invoke::HasBinding(ValueBindings(scope), Qualified::Namespace(IdentifierText(owner))))]
    named_variant: (Scope::Qualified(owner, member), source, expected, scope, id) =>
        crate::variants::PlanNamedVariant(
            crate::variants::SelectVariant(Scope::Qualified(owner, member), ValueBindings(scope)), source, expected, scope, id);
}

#[k::function(partial, internal)]
pub fn PlanRecordOf(
    binding: k::Term<Binding>,
    source: k::Term<Initializers>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanRecordOf;
    named_record_literal_type: (BoundName::Bound(BindingPlace::RecordDeclaration(_, _), actual @ Expected::NamedRecord(_, fields), _),
            source, expected, scope, id) =>
        PlanRecordInitializer(RecordFieldLayout(fields), source, actual, expected, scope, id);
    #[k::equation(owise)]
    unknown_record: (_, _, _, _, _) => Pending::Error("unknown-record-constructor");
}

#[k::function(partial, internal)]
pub fn PlanEmptyRecordOf(binding: k::Term<Binding>, expected: k::Term<TypeRef>) -> k::Term<Plan>;

#[k::function(partial)]
fn PlanRecordInitializer(
    fields: k::Term<List<RecordField>>,
    source: k::Term<Initializers>,
    actual: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    ConstructRecordWithType(
        fields,
        ReadInitializers(
            source,
            FieldTypes(fields, 0),
            InitializerState::Ready(map::empty()),
        ),
        actual,
        expected,
        scope,
        id,
    )
}

k::equations! {
    for PlanEmptyRecordOf;
    empty_named_record_literal: (BoundName::Bound(BindingPlace::RecordDeclaration(_, _), actual @ Expected::NamedRecord(_, []), _), expected) =>
        Pending::Record([], actual, expected);
    #[k::requires(list::size(fields) > 0)]
    missing_named_record_fields: (BoundName::Bound(BindingPlace::RecordDeclaration(_, _), Expected::NamedRecord(_, fields), _), _) =>
        Pending::Error("missing-record-field");
    #[k::equation(owise)]
    unknown_empty_record: (_, _) => Pending::Error("unknown-record-constructor");
}

#[k::function(partial, internal)]
pub fn FieldTypes(
    fields: k::Term<List<RecordField>>,
    index: k::Term<Int>,
) -> k::Term<Map<string::String, ValueType>>;

#[k::function(total, internal)]
pub fn AddFieldType(
    field: k::Term<RecordField>,
    types: k::Term<Map<string::String, ValueType>>,
) -> k::Term<Map<string::String, ValueType>>;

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
pub fn ReadInitializers(
    source: k::Term<Initializers>,
    fields: k::Term<Map<string::String, ValueType>>,
    state: k::Term<RecordInitializers>,
) -> k::Term<RecordInitializers>;

#[k::function(total, internal)]
pub fn AddInitializer(
    source: k::Term<Initializer>,
    fields: k::Term<Map<string::String, ValueType>>,
    state: k::Term<RecordInitializers>,
) -> k::Term<RecordInitializers>;

k::equations! {
    for ReadInitializers;
    another_initializer: (InitializerList::InitializersMore(field, rest), fields, state) =>
        ReadInitializers(rest, fields, AddInitializer(field, fields, state));
    trailing_initializer: (InitializerList::InitializerTrailing(field), fields, state) => AddInitializer(field, fields, state);
}

#[k::equation]
fn last_initializer(
    field: Initializer,
    fields: Map,
    state: RecordInitializers,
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
    fields: k::Term<List<RecordField>>,
    state: k::Term<RecordInitializers>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    ConstructRecordWithType(
        fields,
        state,
        Expected::Fixed(AggregateType::Record(fields)),
        expected,
        scope,
        id,
    )
}

#[k::function(partial)]
fn ConstructRecordWithType(
    fields: k::Term<List<RecordField>>,
    state: k::Term<RecordInitializers>,
    actual: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for ConstructRecordWithType;
    bad_initializers: (_, InitializerState::Error(reason), _, _, _, _) => Pending::Error(reason);
    #[k::requires(map::size(values) != list::size(fields))]
    missing_initializers: (fields, InitializerState::Ready(values), _, _, _, _) => Pending::Error("missing-record-field");
    #[k::requires(map::size(values) == list::size(fields))]
    complete_literal: (fields, InitializerState::Ready(values), actual, expected, scope, id) =>
        Pending::Record(PlanRecordFields(fields, 0, values, scope, id), actual, expected);
}

#[k::function(partial, internal)]
pub fn PlanRecordFields(
    fields: k::Term<List<RecordField>>,
    index: k::Term<Int>,
    values: k::Term<Map<string::String, SourceExpr>>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<List<Plan>>;

#[k::function(partial, internal)]
pub fn PlanRecordField(
    field: k::Term<RecordField>,
    values: k::Term<Map<string::String, SourceExpr>>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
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

#[k::function(partial, internal)]
pub fn RecordPatternType(
    name: k::Term<ScopedName>,
    visible: k::Term<Map<BindingName, Binding>>,
) -> k::Term<crate::annotations::AnnotationResolution> {
    crate::annotations::ScopedAnnotation(RecordPatternAnnotation(name), visible)
}

#[k::function(partial)]
fn RecordPatternAnnotation(name: k::Term<ScopedName>)
-> k::Term<starstream_syntax::TypeAnnotation>;

#[k::equation]
fn local_record_pattern_annotation(
    name: SourceIdentifier,
    k::term![RecordPatternAnnotation(name)]: k::Term<starstream_syntax::TypeAnnotation>,
) -> k::Term<starstream_syntax::TypeAnnotation> {
    starstream_syntax::Annotation::Named(name)
}

#[k::equation]
fn qualified_record_pattern_annotation(
    name: starstream_syntax::QualifiedName,
    k::term![RecordPatternAnnotation(name)]: k::Term<starstream_syntax::TypeAnnotation>,
) -> k::Term<starstream_syntax::TypeAnnotation> {
    starstream_syntax::Annotation::QualifiedType(name)
}

#[k::function(partial, internal)]
pub fn RecordPatternReference(
    name: k::Term<ScopedName>,
    visible: k::Term<Map<BindingName, Binding>>,
    layout: k::Term<ValueType>,
) -> k::Term<TypeRef> {
    RecordPatternReferenceOf(
        crate::annotations::ScopedValueAnnotation(RecordPatternAnnotation(name), visible),
        layout,
    )
}

#[k::function(partial)]
fn RecordPatternReferenceOf(
    annotation: k::Term<crate::annotations::AnnotationResolution>,
    layout: k::Term<ValueType>,
) -> k::Term<TypeRef>;

k::equations! {
    for RecordPatternReferenceOf;
    declared_record_pattern: (crate::annotations::ResolvedAnnotation::NamedRecord(name, fields, _), _) =>
        Expected::NamedRecord(name, fields);
    #[k::equation(owise)]
    structural_record_pattern: (_, layout) => Expected::Fixed(layout);
}

#[k::function(partial, internal)]
pub fn PlanRecordBinding(
    shape: k::Term<crate::annotations::AnnotationResolution>,
    written: k::Term<string::String>,
    pattern: k::Term<starstream_syntax::pattern::StructuredBindingPattern>,
    ty: k::Term<TypeRef>,
    context: k::Term<crate::product::ProductPatternContext>,
    value: k::Term<Plan>,
    next: k::Term<starstream_syntax::Body>,
    destination: k::Term<crate::plan::BodyDestination>,
    scope: k::Term<crate::plan::Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanRecordBinding;
    bind_record_pattern: (crate::annotations::ResolvedAnnotation::Known(AggregateType::Record(fields)),
            written, pattern, ty, context, value, next, destination, scope, id) =>
        Pending::Initialize(id, value, PlanRecordBindingBody(fields, written, pattern, ty, context, next, destination, scope, id));
    #[k::equation(owise)]
    unknown_record_pattern: (_, _, _, _, _, value, _, _, _, _) =>
        Pending::CheckRemainder(value, Pending::Error("unknown-record-constructor"));
}

#[k::function(partial, internal)]
pub fn PlanRecordBindingBody(
    fields: k::Term<List<RecordField>>,
    written: k::Term<string::String>,
    pattern: k::Term<starstream_syntax::pattern::StructuredBindingPattern>,
    ty: k::Term<TypeRef>,
    context: k::Term<crate::product::ProductPatternContext>,
    next: k::Term<starstream_syntax::Body>,
    destination: k::Term<crate::plan::BodyDestination>,
    scope: k::Term<crate::plan::Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan> {
    let record = Expected::Fixed(AggregateType::Record(fields));
    let binding = PatternContext::RecordBinding(PatternMutable(context), PatternPublic(context));
    let bound = PrepareRecordBinding(fields, pattern, scope, binding, id);
    let state = RecordBindingState(bound, record, id, true);
    let success = RecordBindingContinuation(
        state,
        ty,
        written,
        RecordCaseBindings(bound),
        next,
        destination,
        Child(id, 3),
    );
    Pending::CheckBindingType(
        ty,
        record,
        PlanIrrefutableRecordBody(RecordPatternTests(state), state, success),
    )
}

#[k::function(partial)]
fn RecordBindingContinuation(
    state: k::Term<PatternState>,
    subject: k::Term<TypeRef>,
    written: k::Term<string::String>,
    fields: k::Term<List<PlannedVariantBinding>>,
    next: k::Term<starstream_syntax::Body>,
    destination: k::Term<crate::plan::BodyDestination>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for RecordBindingContinuation;
    check_fields_before_irrefutability: (BindingState::Ready(scope, steps), subject, written, fields, next, destination, id) =>
        ApplyBindingSteps(steps, Pending::CheckIrrefutableRecord(subject, written, fields,
            crate::plan::PlanBody(next, destination, scope, id)));
    #[k::equation(owise)]
    reject_bad_record_fields: (state, _, _, _, next, destination, id) => PlanBoundBody(state, next, destination, id);
}

#[k::function(partial)]
fn PlanIrrefutableRecordBody(
    tests: k::Term<ProductTests>,
    state: k::Term<PatternState>,
    success: k::Term<Plan>,
) -> k::Term<Plan>;

k::equations! {
    for PlanIrrefutableRecordBody;
    body_after_irrefutable_pattern: (ProductTest::End(), _, success) => success;
    #[k::equation(owise)]
    check_tested_record_binding: (tests, BindingState::Ready(_, steps), success) =>
        PlanTestedRecordBinding(SubtractProductTests([Region::Region(map::empty())], tests), tests, steps, success);
}

#[k::function(partial)]
fn PlanTestedRecordBinding(
    coverage: k::Term<ProductCoverage>,
    tests: k::Term<ProductTests>,
    steps: k::Term<crate::product::PatternSteps>,
    success: k::Term<Plan>,
) -> k::Term<Plan>;

k::equations! {
    for PlanTestedRecordBinding;
    exhaustive_record_binding: (Coverage::Remaining(true, []), tests, _, success) =>
        Pending::ProductBinding(tests, success);
    #[k::equation(owise)]
    check_refutable_pattern_types: (_, _, steps, _) =>
        ApplyBindingSteps(steps, Pending::Error("refutable-let-pattern"));
}

#[k::function(partial, internal)]
pub fn PlanNamedRecordArm(
    fields: k::Term<List<RecordField>>,
    name: k::Term<ScopedName>,
    pattern: k::Term<starstream_syntax::pattern::StructuredBindingPattern>,
    body: k::Term<starstream_syntax::Body>,
    slot: k::Term<Int>,
    subject: k::Term<TypeRef>,
    result: k::Term<crate::plan::BodyDestination>,
    scope: k::Term<crate::plan::Scope>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    let expected = Expected::Fixed(AggregateType::Record(fields));
    let fields = PrepareRecordBinding(
        fields,
        pattern,
        scope,
        PatternContext::LetElse(false, false),
        id,
    );
    let checked = RecordBindingState(fields, expected, slot, false);
    FinishNamedRecordArm(
        checked,
        RecordCaseBindings(fields),
        subject,
        expected,
        WrittenRecordName(name),
        body,
        result,
        Child(id, 3),
        rest,
    )
}

#[k::function(partial, internal)]
pub fn WrittenRecordName(name: k::Term<ScopedName>) -> k::Term<string::String>;

#[k::equation]
fn local_written_record_name(
    name: SourceIdentifier,
    k::term![WrittenRecordName(name)]: k::Term<string::String>,
) -> k::Term<string::String> {
    IdentifierText(name)
}

k::equations! {
    for WrittenRecordName;
    qualify_written_record_name: (Scope::Qualified(_, member)) => WrittenRecordName(member);
}

#[k::function(partial)]
fn RecordCaseBindings(fields: k::Term<VariantBindings>) -> k::Term<List<PlannedVariantBinding>>;

k::equations! {
    for RecordCaseBindings;
    checked_record_case_bindings: (BoundFields::Ready(_, _, fields, _, _)) => fields;
    #[k::equation(owise)]
    invalid_record_case_bindings: (_) => [];
}

#[k::function(partial)]
fn FinishNamedRecordArm(
    binding: k::Term<PatternState>,
    fields: k::Term<List<PlannedVariantBinding>>,
    subject: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
    written: k::Term<string::String>,
    body: k::Term<starstream_syntax::Body>,
    result: k::Term<crate::plan::BodyDestination>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

k::equations! {
    for FinishNamedRecordArm;
    unmodeled_record_binding: (BindingState::Unsupported(), _, _, _, _, _, _, _, _) => PlannedArm::Unsupported();
    #[k::equation(owise)]
    planned_record_binding: (binding, fields, subject, expected, written, body, result, id, rest) =>
        PlannedArm::Record(subject, expected, written,
            crate::record_coverage::RecordTests::Case(RecordPatternTests(binding), fields),
            PlanBoundBody(binding, body, result, id), rest);
}

#[k::function(partial)]
fn PrepareRecordBinding(
    fields: k::Term<List<RecordField>>,
    pattern: k::Term<starstream_syntax::pattern::StructuredBindingPattern>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<crate::product::ProductPatternContext>,
    id: k::Term<Int>,
) -> k::Term<crate::variants::VariantBindings> {
    crate::variants::BindRecordPattern(
        pattern,
        crate::variants::BoundFields::Ready(
            crate::variants::VariantFieldSlots(fields, 0, Child(id, 2)),
            set::empty(),
            [],
            scope,
            context,
        ),
    )
}

#[k::function(partial, internal)]
pub fn PlanRecordElseBody(
    fields: k::Term<List<RecordField>>,
    pattern: k::Term<starstream_syntax::pattern::StructuredBindingPattern>,
    ty: k::Term<TypeRef>,
    context: k::Term<crate::product::ProductPatternContext>,
    next: k::Term<starstream_syntax::Body>,
    destination: k::Term<crate::plan::BodyDestination>,
    scope: k::Term<crate::plan::Scope>,
    id: k::Term<Int>,
    fallback: k::Term<Plan>,
) -> k::Term<Plan> {
    let record = Expected::Fixed(AggregateType::Record(fields));
    let state = RecordBindingState(
        PrepareRecordBinding(fields, pattern, scope, context, id),
        record,
        id,
        true,
    );
    crate::control::PlanProductElseTests(
        RecordPatternTests(state),
        Pending::CheckBindingType(
            ty,
            record,
            PlanBoundBody(state, next, destination, Child(id, 3)),
        ),
        fallback,
    )
}

#[k::function(partial)]
fn RecordPatternTests(state: k::Term<PatternState>) -> k::Term<ProductTests>;

k::equations! {
    for RecordPatternTests;
    checked_fields: (BindingState::Ready(_, steps)) => ExtractProductTests(steps, ProductTest::End());
    #[k::equation(owise)]
    prior_binding_failure: (_) => ProductTest::End();
}

#[k::function(partial)]
fn RecordBindingState(
    bound: k::Term<VariantBindings>,
    record: k::Term<TypeRef>,
    slot: k::Term<Int>,
    projected_variants: k::Term<Bool>,
) -> k::Term<PatternState>;

k::equations! {
    for RecordBindingState;
    #[k::requires(map::size(pending) == 0)]
    checked_record_fields: (BoundFields::Ready(pending, _, bindings, scope, _), record, slot, projected_variants) =>
        ProductFieldSteps(bindings, record, BindingPlace::Local(slot), BindingState::Ready(scope, BindingStep::End()), projected_variants);
    #[k::requires(map::size(pending) > 0)]
    missing_record_fields: (BoundFields::Ready(pending, _, bindings, _, _), _, _, _) =>
        BindingState::ErrorAfterChecks("missing-record-field", FieldPatternChecks(bindings, BindingStep::End()));
    rejected_record_fields: (BoundFields::Error(reason, checks), _, _, _) =>
        BindingState::ErrorAfterChecks(reason, checks);
    unsupported_record_fields: (BoundFields::Unsupported(), _, _, _) => BindingState::Unsupported();
}

#[k::function(partial, internal)]
pub fn ProductFieldSteps(
    bindings: k::Term<List<PlannedVariantBinding>>,
    owner: k::Term<TypeRef>,
    place: k::Term<Place>,
    state: k::Term<PatternState>,
    projected_variants: k::Term<Bool>,
) -> k::Term<PatternState>;

k::equations! {
    for ProductFieldSteps;
    copy_field: ([FieldSlot::Field(index, target, ty), rest @ ..], owner, place, BindingState::Ready(scope, steps), variants) =>
        ProductFieldSteps(rest, owner, place, BindingState::Ready(scope,
            BindingStep::Copy(target, ProductFieldPlace(owner, place, index), ty, steps)), variants);
    check_record_unit_field: ([FieldSlot::UnitConstraint(_, ty), rest @ ..], owner, place, BindingState::Ready(scope, steps), variants) =>
        ProductFieldSteps(rest, owner, place, BindingState::Ready(scope,
            BindingStep::Check(ty, Expected::Fixed(AggregateType::Unit()), steps)), variants);
    test_boolean_field: ([FieldSlot::Boolean(index, _, ty, value), rest @ ..], owner, place, BindingState::Ready(scope, steps), variants) =>
        ProductFieldSteps(rest, owner, place, BindingState::Ready(scope,
            BindingStep::TestBoolean(ProductFieldPlace(owner, place, index), ty, value, steps)), variants);
    test_integer_field: ([FieldSlot::Integer(index, _, ty, literal), rest @ ..], owner, place, BindingState::Ready(scope, steps), variants) =>
        ProductFieldSteps(rest, owner, place, BindingState::Ready(scope,
            BindingStep::TestInteger(ProductFieldPlace(owner, place, index), ty, literal, steps)), variants);
    nested_product_fields: ([FieldSlot::Product(index, ty, children), rest @ ..], owner, place, state, variants) =>
        ProductFieldSteps(rest, owner, place,
            ProductFieldSteps(children, ty, ProductFieldPlace(owner, place, index), state, variants), variants);
    nested_record_steps: ([FieldSlot::RecordProduct(index, ty, _, children), rest @ ..], owner, place, state, variants) =>
        ProductFieldSteps(rest, owner, place,
            ProductFieldSteps(children, ty, ProductFieldPlace(owner, place, index), state, variants), variants);
    test_variant_field: ([FieldSlot::Nested(index, ty, tag, count, fields, _), rest @ ..], owner, place, BindingState::Ready(scope, steps), true) =>
        ProductFieldSteps(rest, owner, place, BindingState::Ready(scope,
            BindingStep::TestVariant(ProductFieldPlace(owner, place, index), ty, tag, count, fields, steps)), true);
    unsupported_variant_field: ([FieldSlot::Nested(_, _, _, _, _, _), ..], _, _, _, false) => BindingState::Unsupported();
    all_field_steps: ([], _, _, state, _) => state;
    #[k::equation(owise)]
    prior_failure: (_, _, _, state, _) => state;
}

#[k::function(partial)]
fn ProductFieldPlace(
    owner: k::Term<TypeRef>,
    place: k::Term<Place>,
    index: k::Term<Int>,
) -> k::Term<Place>;

k::equations! {
    for ProductFieldPlace;
    project_record_member: (ty @ Expected::Fixed(AggregateType::Record(_)), place, index) =>
        BindingPlace::RecordElement(place, ty, index);
    project_tuple_member: (ty @ Expected::Fixed(AggregateType::Tuple(_)), place, index) =>
        BindingPlace::Element(place, ty, index);
}
