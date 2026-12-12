//! Resolve enum variants and scope their payload bindings.

use crate::control::{ArmPlan, MatchPreludeLayout, PlannedArm};
use crate::invoke::FindBinding;
use crate::names::IdentifierText;
use crate::plan::{
    Binding, BindingName, BindingPlace, BodyDestination, BoundName, Child, Lexical, LocalPlace,
    Pending, Plan, PlanBody, PlanValue, Qualified, ValueScope,
};
use crate::product::{
    ApplyBindingSteps, BindingState, BindingStep, PatternContext, PatternMutable, PatternPublic,
    PatternState, PatternSteps, ProductPatternContext,
};
use crate::qualified::{
    EnumVariantBinding, Lookup, QualifiedLookup, ResolveQualifiedNamespace, VariantParameterTypes,
};
use crate::record::{ConstructRecord, FieldTypes, InitializerState, ReadInitializers};
use crate::types::{
    Expected, Prelude, PreludeEnum, PreludeShape, RefMembers, Resolved, Shape, TypeRef, TypeRefs,
    Types,
};
use k::builtin::{Bool, Int, List, Map, Set, kequal, list, map, set, string};
use starstream_syntax::aggregate::Initializers;
use starstream_syntax::pattern::{
    Field as SourceField, PatternArgumentList, PatternArguments, PatternField, PatternFieldList,
    PatternFields, Structure, StructuredBindingPattern,
};
use starstream_syntax::{
    ActualArguments, Arguments, BindingElements, BindingItems, BindingPattern, Body, RadixInteger,
    Scope, ScopedName, SourceExpr, SourceIdentifier, TuplePattern, TuplePatternSyntax, UnitExpr,
};
use starstream_typed_ast::aggregate::{
    EnumVariant, Field, Payload, RecordField, Variant, VariantPayload,
};
use starstream_typed_ast::call::Callee;
use starstream_typed_ast::structural_type::StructuralType;
use starstream_typed_ast::value_type::{AggregateType, ValueType, ValueTypes};

k::sorts! { VariantSelection; PlannedVariantBinding; VariantBindings; }

#[k::constructors(sort = VariantSelection, result = k::KResult, internal)]
pub enum Selected {
    #[k::syntax("#knownVariant({index}, {payload}, {ty})")]
    Known {
        index: Int,
        payload: VariantPayload,
        ty: TypeRef,
    },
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
    #[k::syntax("#plannedUnitConstraint({index}, {ty})")]
    UnitConstraint { index: Int, ty: TypeRef },
    #[k::syntax("#plannedFieldBoolean({index}, {slot}, {ty}, {value})")]
    Boolean {
        index: Int,
        slot: Int,
        ty: TypeRef,
        value: Bool,
    },
    #[k::syntax("#plannedFieldInteger({index}, {slot}, {ty}, {literal})")]
    Integer {
        index: Int,
        slot: Int,
        ty: TypeRef,
        literal: Plan,
    },
    #[k::syntax("#plannedNestedProductField({index}, {ty}, {bindings})")]
    Product {
        index: Int,
        ty: TypeRef,
        bindings: List<PlannedVariantBinding>,
    },
    #[k::syntax("#plannedNestedRecordField({index}, {ty}, {written}, {bindings})")]
    RecordProduct {
        index: Int,
        ty: TypeRef,
        written: string::String,
        bindings: List<PlannedVariantBinding>,
    },
    #[k::syntax("#plannedProjectedProductField({index}, {slot}, {ty}, {steps})")]
    ProjectedProduct {
        index: Int,
        slot: Int,
        ty: TypeRef,
        steps: PatternSteps,
    },
    #[k::syntax("#plannedProjectedTupleField({index}, {slot}, {ty}, {bindings}, {steps})")]
    ProjectedTuple {
        index: Int,
        slot: Int,
        ty: TypeRef,
        bindings: List<PlannedVariantBinding>,
        steps: PatternSteps,
    },
    #[k::syntax(
        "#plannedProjectedRecordField({index}, {slot}, {ty}, {written}, {bindings}, {steps})"
    )]
    ProjectedRecord {
        index: Int,
        slot: Int,
        ty: TypeRef,
        written: string::String,
        bindings: List<PlannedVariantBinding>,
        steps: PatternSteps,
    },
    #[k::syntax("#plannedNestedVariantField({index}, {ty}, {tag}, {count}, {bindings}, {checks})")]
    Nested {
        index: Int,
        ty: TypeRef,
        tag: Int,
        count: Int,
        bindings: List<PlannedVariantBinding>,
        checks: PatternSteps,
    },
}

#[k::constructors(sort = VariantBindings, result = k::KResult, internal)]
pub enum BoundFields {
    #[k::syntax("#variantBoundFields({pending}, {seen}, {bindings}, {scope}, {context})")]
    Ready {
        pending: Map<string::String, PlannedVariantBinding>,
        seen: Set<string::String>,
        bindings: List<PlannedVariantBinding>,
        scope: crate::plan::Scope,
        context: ProductPatternContext,
    },
    #[k::syntax("#positionalVariantBindings({bindings}, {scope}, {context})")]
    Positional {
        bindings: List<PlannedVariantBinding>,
        scope: crate::plan::Scope,
        context: ProductPatternContext,
    },
    #[k::syntax("#variantFieldError({reason}, {checks})")]
    Error {
        reason: string::String,
        checks: PatternSteps,
    },
    #[k::syntax("#variantFieldUnsupported")]
    Unsupported(),
}

#[k::function(partial, internal)]
pub fn SelectVariant(
    name: k::Term<ScopedName>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<VariantSelection>;

#[k::equation]
#[k::requires(HasVariantOwner(IdentifierText(owner), scope))]
fn select_local_variant(
    owner: SourceIdentifier,
    name: SourceIdentifier,
    scope: Map,
    k::term![SelectVariant(Scope::Qualified(owner, name), scope)]: k::Term<VariantSelection>,
) -> k::Term<VariantSelection> {
    VariantOfType(
        EnumVariantBinding(
            FindBinding(scope, Qualified::Type(IdentifierText(owner))),
            scope,
        ),
        IdentifierText(name),
    )
}

#[k::equation]
#[k::requires(!HasVariantOwner(IdentifierText(owner), scope))]
fn missing_local_variant_namespace(
    owner: SourceIdentifier,
    name: SourceIdentifier,
    scope: Map,
    k::term![SelectVariant(Scope::Qualified(owner, name), scope)]: k::Term<VariantSelection>,
) -> k::Term<VariantSelection> {
    Selected::MissingNamespace(IdentifierText(owner))
}

#[k::function(partial)]
fn HasVariantOwner(
    owner: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Bool> {
    if crate::invoke::HasBinding(scope, Qualified::Namespace(owner)) {
        true
    } else {
        !kequal::eq(
            EnumVariantBinding(FindBinding(scope, Qualified::Type(owner)), scope),
            BoundName::Missing(),
        )
    }
}

#[k::equation]
fn select_nested_variant(
    owner: SourceIdentifier,
    rest: starstream_syntax::QualifiedName,
    scope: Map,
    k::term![SelectVariant(Scope::Qualified(owner, rest), scope)]: k::Term<VariantSelection>,
) -> k::Term<VariantSelection> {
    SelectResolvedVariant(ResolveQualifiedNamespace(
        IdentifierText(owner),
        rest,
        scope,
    ))
}

#[k::equation]
fn unsupported_variant_path(
    _name: SourceIdentifier,
    k::term![SelectVariant(_name, _)]: k::Term<VariantSelection>,
) -> k::Term<VariantSelection> {
    Selected::Unsupported()
}

#[k::function(total)]
fn SelectResolvedVariant(target: k::Term<QualifiedLookup>) -> k::Term<VariantSelection>;

k::equations! {
    for SelectResolvedVariant;
    resolved_nested_variant: (Lookup::Variant(variant)) => variant;
    missing_nested_variant_namespace: (Lookup::MissingNamespace(name)) => Selected::MissingNamespace(name);
    non_variant_qualified_target: (Lookup::Callable(_)) => Selected::Unsupported();
}

#[k::function(partial, internal)]
pub fn VariantOfType(
    binding: k::Term<Binding>,
    name: k::Term<string::String>,
) -> k::Term<VariantSelection>;

k::equations! {
    for VariantOfType;
    find_declared_enum_variant: (BoundName::Bound(_, ty @ Expected::DeclaredEnum(_, AggregateType::Enum(_, variants), _), _), name) =>
        FindVariant(variants, 0, name, ty);
    find_enum_variant: (BoundName::Bound(_, ty @ Expected::Fixed(AggregateType::Enum(_, variants)), _), name) =>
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
    variants: k::Term<List<EnumVariant>>,
    index: k::Term<Int>,
    name: k::Term<string::String>,
    ty: k::Term<TypeRef>,
) -> k::Term<VariantSelection>;

#[k::function(partial, internal)]
pub fn FindVariantCase(
    variant: k::Term<EnumVariant>,
    variants: k::Term<List<EnumVariant>>,
    index: k::Term<Int>,
    name: k::Term<string::String>,
    ty: k::Term<TypeRef>,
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

#[k::function(partial)]
fn VariantLayout(ty: k::Term<TypeRef>) -> k::Term<ValueType>;

k::equations! {
    for VariantLayout;
    declared_variant_layout: (Expected::DeclaredEnum(_, layout, _)) => layout;
    structural_variant_layout: (Expected::Fixed(layout)) => layout;
}

#[k::function(total, internal)]
pub fn PlanUnitVariant(
    variant: k::Term<VariantSelection>,
    expected: k::Term<TypeRef>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanPreludeVariantCall(
    variant: k::Term<VariantSelection>,
    arguments: k::Term<Arguments>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial)]
fn PlanPreludeResultCall(
    index: k::Term<Int>,
    arguments: k::Term<Arguments>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan> {
    let ok = Expected::Inferred(Child(site, 1));
    let err = Expected::Inferred(Child(site, 2));
    let inferred = Expected::PreludeEnum(
        Prelude::Result(),
        RefMembers::More(ok, RefMembers::More(err, RefMembers::End())),
    );
    Pending::Variant(
        index,
        list::item(PlanPreludePayload(
            arguments,
            kequal::ite(index == 0, ok, err),
            scope,
            Child(site, 3),
        )),
        inferred,
        expected,
        "call-argument-type",
    )
}

#[k::function(partial)]
fn PlanPreludePayload(
    arguments: k::Term<Arguments>,
    ty: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    site: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(
    total,
    underspecified = "only called when PreludeGenericOwner holds",
    internal
)]
pub fn RejectEmptyPreludeCall(variant: k::Term<VariantSelection>) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanNamedVariant(
    variant: k::Term<VariantSelection>,
    source: k::Term<Initializers>,
    expected: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(total, internal)]
pub fn PlanEmptyNamedVariant(
    variant: k::Term<VariantSelection>,
    expected: k::Term<TypeRef>,
) -> k::Term<Plan>;

#[k::function(total, internal)]
pub fn TagNamedVariant(
    record: k::Term<Plan>,
    index: k::Term<Int>,
    ty: k::Term<TypeRef>,
) -> k::Term<Plan>;

#[k::function(total)]
fn PlanBareTupleConstructor(
    index: k::Term<Int>,
    members: k::Term<ValueTypes>,
    result: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
) -> k::Term<Plan>;

k::equations! {
    for PlanBareTupleConstructor;
    typed_data_context: (_, _, _, Expected::Fixed(_)) => Pending::Error("type-mismatch");
    declared_enum_context: (_, _, _, Expected::DeclaredEnum(_, _, _)) => Pending::Error("type-mismatch");
    inferred_constructor_reference: (index, members, result @ Expected::DeclaredEnum(owner, _, _),
        expected @ Expected::Inferred(_)) =>
        Pending::UncalledFunction(Callee::EnumVariantConstructor(owner, index), VariantParameterTypes(members),
            result, expected);
    #[k::equation(owise)]
    first_class_constructor_required: (_, _, _, _) => Pending::Unsupported();
}

k::equations! {
    for PlanUnitVariant;
    unit_value: (Selected::Known(index, Payload::Unit(), ty), expected, _) =>
        Pending::Variant(index, [], ty, expected, "record-field-type");
    tuple_constructor_value: (Selected::Known(index, Payload::Tuple(members), result), expected, _) =>
        PlanBareTupleConstructor(index, members, result, expected);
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
    missing_prelude_call: (Selected::Unknown(), _, _, _, _) => Pending::Error("unbound-name");
}

k::equations! {
    for PlanPreludePayload;
    excess_prelude_arguments: (ActualArguments::More(_, _), _, _, _) => Pending::Error("call-argument-count");
    trailing_prelude_argument: (ActualArguments::Trailing(value), ty, scope, site) => PlanValue(value, ty, scope, site);
}

#[k::equation]
fn single_prelude_argument(
    value: SourceExpr,
    ty: TypeRef,
    scope: ValueScope,
    site: Int,
    k::term![PlanPreludePayload(value, ty, scope, site)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanValue(value, ty, scope, site)
}

k::equations! {
    for RejectEmptyPreludeCall;
    option_none_has_no_call: (Selected::OptionNone()) => Pending::Error("not-callable");
    option_some_needs_payload: (Selected::OptionSome()) => Pending::Error("call-argument-count");
    result_needs_payload: (Selected::ResultCase(_)) => Pending::Error("call-argument-count");
    unknown_nullary_prelude_name: (Selected::Unknown()) => Pending::Error("unbound-name");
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
    for PlanEmptyNamedVariant;
    empty_named_value: (Selected::Known(index, Payload::Record([]), ty), expected) =>
        Pending::Variant(index, [], ty, expected, "record-field-type");
    #[k::requires(list::size(fields) > 0)]
    missing_named_value_fields: (Selected::Known(_, Payload::Record(fields), _), _) =>
        Pending::Error("missing-record-field");
    missing_empty_named_variant_namespace: (Selected::MissingNamespace(name), _) =>
        Pending::UnknownNamespace(name);
    #[k::equation(owise)]
    unknown_empty_named_variant: (_, _) => Pending::Error("unknown-record-constructor");
}

k::equations! {
    for TagNamedVariant;
    tag_record_payload: (Pending::Record(fields, _, expected), index, ty) =>
        Pending::Variant(index, fields, ty, expected, "record-field-type");
    #[k::equation(owise)]
    invalid_record_payload: (plan, _, _) => plan;
}

#[k::function(partial, internal)]
pub fn PlanUnitVariantArm(
    variant: k::Term<VariantSelection>,
    body: k::Term<Body>,
    scrutinee: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    scope: k::Term<crate::plan::Scope>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn PlanNamedVariantArm(
    variant: k::Term<VariantSelection>,
    pattern: k::Term<StructuredBindingPattern>,
    body: k::Term<Body>,
    scrutinee: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn PlanTupleVariantArm(
    variant: k::Term<VariantSelection>,
    fields: k::Term<List<BindingPattern>>,
    body: k::Term<Body>,
    scrutinee: k::Term<TypeRef>,
    layout: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

#[k::function(partial, internal)]
pub fn AssembleVariantArm(
    bound: k::Term<VariantBindings>,
    index: k::Term<Int>,
    ty: k::Term<TypeRef>,
    body: k::Term<Body>,
    scrutinee: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
    subject_error: k::Term<string::String>,
) -> k::Term<ArmPlan>;

k::equations! {
    for PlanUnitVariantArm;
    unit_arm: (Selected::Known(index, Payload::Unit(), ty), body, scrutinee, result, scope, id, rest) =>
        PlannedArm::Variant(scrutinee, Expected::Fixed(VariantLayout(ty)), index, [], PlanBody(body, result, scope, Child(id, 1)), rest, "enum-scrutinee-mismatch");
    option_none_arm: (Selected::OptionNone(), body, scrutinee, result, scope, id, rest) =>
        PlannedArm::Variant(scrutinee,
            Expected::PreludeEnum(Prelude::Option(), RefMembers::More(Expected::Inferred(Child(id, 2)), RefMembers::End())), 0, [],
            PlanBody(body, result, scope, Child(id, 1)), rest, "enum-scrutinee-mismatch");
    positional_function_is_not_unit_pattern: (Selected::Known(_, payload @ Payload::Tuple(_), _), _, _, _, _, _, _) =>
        PlannedArm::Invalid(WrongVariantConstructorForm(Nested::Unit(), PayloadForm(payload)));
    bare_option_some: (Selected::OptionSome(), _, _, _, _, _, _) =>
        PlannedArm::Invalid(WrongVariantConstructorForm(Nested::Unit(), ConstructorForm::Positional(1)));
    bare_result_constructor: (Selected::ResultCase(_), _, _, _, _, _, _) =>
        PlannedArm::Invalid(WrongVariantConstructorForm(Nested::Unit(), ConstructorForm::Positional(1)));
    missing_unit_pattern_namespace: (Selected::MissingNamespace(_), _, _, _, _, _, _) =>
        PlannedArm::Invalid("unknown-namespace");
    unsupported_unit_arm: (Selected::Unsupported(), _, _, _, _, _, _) => PlannedArm::Unsupported();
    #[k::equation(owise)]
    unknown_unit_pattern: (_, _, _, _, _, _, _) => PlannedArm::Invalid("unbound-name");
}

k::equations! {
    for PlanNamedVariantArm;
    named_arm: (Selected::Known(index, Payload::Record(fields), ty), pattern, body, scrutinee, result, scope, context, id, rest) =>
        AssembleNamedVariantArm(BindRecordPattern(pattern, BoundFields::Ready(VariantFieldSlots(fields, 0, Child(id, 2)),
            set::empty(), [], scope, context)),
            index, Expected::Fixed(VariantLayout(ty)), body, scrutinee, result, Child(id, 1), context, rest);
    missing_record_pattern_namespace: (Selected::MissingNamespace(_), _, _, _, _, _, _, _, _) =>
        PlannedArm::Invalid("unknown-namespace");
    unsupported_named_arm: (Selected::Unsupported(), _, _, _, _, _, _, _, _) => PlannedArm::Unsupported();
    #[k::equation(owise)]
    unknown_named_pattern: (_, _, _, _, _, _, _, _, _) => PlannedArm::Invalid("unknown-record-constructor");
}

k::equations! {
    for PlanTupleVariantArm;
    #[k::requires(list::size(fields) == list::size(VariantParameterTypes(members)))]
    tuple_arm: (Selected::Known(index, Payload::Tuple(members), ty), fields, body, scrutinee, _, result, scope, context, id, rest) =>
        AssemblePositionalVariantArm(BindTupleVariantFields(fields, Shape(members), 0, Child(id, 2),
            BoundFields::Positional([], scope, context)),
            index, Expected::Fixed(VariantLayout(ty)), body, scrutinee, result, Child(id, 1), context, rest);
    #[k::requires(list::size(fields) != list::size(VariantParameterTypes(members)))]
    wrong_tuple_arity: (Selected::Known(_, Payload::Tuple(members), _), fields, _, _, _, _, _, _, _, _) =>
        PlannedArm::Invalid("enum-payload-mismatch");
    option_some_tuple: (Selected::OptionSome(), [field], body, scrutinee, layout, result, scope, context, id, rest) =>
        PlanPreludeTupleArm(Prelude::Option(), 1, field, body, scrutinee, layout, result, scope, context, id, rest);
    #[k::requires(list::size(fields) != 1)]
    wrong_option_some_arity: (Selected::OptionSome(), fields, _, _, _, _, _, _, _, _) => PlannedArm::Invalid("enum-payload-mismatch");
    result_tuple_arm: (Selected::ResultCase(index), [field], body, scrutinee, layout, result, scope, context, id, rest) =>
        PlanPreludeTupleArm(Prelude::Result(), index, field, body, scrutinee, layout, result, scope, context, id, rest);
    #[k::requires(list::size(fields) != 1)]
    wrong_result_arity: (Selected::ResultCase(_), fields, _, _, _, _, _, _, _, _) => PlannedArm::Invalid("enum-payload-mismatch");
    missing_tuple_pattern_namespace: (Selected::MissingNamespace(_), _, _, _, _, _, _, _, _, _) =>
        PlannedArm::Invalid("unknown-namespace");
    missing_tuple_constructor: (Selected::Unknown(), _, _, _, _, _, _, _, _, _) => PlannedArm::Invalid("unbound-name");
    unit_is_not_tuple_constructor: (Selected::Known(_, Payload::Unit(), _), fields, _, _, _, _, _, _, _, _) =>
        PlannedArm::Invalid(WrongVariantConstructorForm(Nested::Tuple(fields), ConstructorForm::Unit()));
    named_is_not_tuple_constructor: (Selected::Known(_, Payload::Record(_), _), fields, _, _, _, _, _, _, _, _) =>
        PlannedArm::Invalid(WrongVariantConstructorForm(Nested::Tuple(fields), ConstructorForm::Named()));
    option_none_is_not_tuple: (Selected::OptionNone(), _, _, _, _, _, _, _, _, _) => PlannedArm::Invalid("unbound-name");
    unsupported_tuple_arm: (Selected::Unsupported(), _, _, _, _, _, _, _, _, _) => PlannedArm::Invalid("unbound-name");
}

#[k::function(partial)]
fn PlanPreludeTupleArm(
    scheme: k::Term<PreludeEnum>,
    index: k::Term<Int>,
    pattern: k::Term<BindingPattern>,
    body: k::Term<Body>,
    scrutinee: k::Term<TypeRef>,
    layout: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
    id: k::Term<Int>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan> {
    let first = Expected::Inferred(Child(id, 3));
    let second = Expected::Inferred(Child(id, 4));
    let arguments = PreludeArmArguments(scheme, first, second);
    let inferred = PreludeArmPayload(
        scheme,
        index,
        Expected::PreludeEnum(scheme, arguments),
        first,
    );
    let known = PreludeArmPayload(scheme, index, layout, inferred);
    AssemblePositionalVariantArm(
        BindPreludeTupleField(
            BindTupleVariantFields(
                [pattern],
                RefMembers::More(inferred, RefMembers::End()),
                0,
                Child(id, 2),
                BoundFields::Positional([], scope, context),
            ),
            pattern,
            MatchPreludeLayout(known),
            layout,
            scheme,
            scope,
            context,
            Child(id, 2),
        ),
        index,
        Expected::PreludeEnum(scheme, arguments),
        body,
        scrutinee,
        result,
        Child(id, 1),
        context,
        rest,
    )
}

#[k::function(total)]
fn PreludeArmArguments(
    scheme: k::Term<PreludeEnum>,
    first: k::Term<TypeRef>,
    second: k::Term<TypeRef>,
) -> k::Term<TypeRefs>;

k::equations! {
    for PreludeArmArguments;
    option_arguments: (Prelude::Option(), first, _) => RefMembers::More(first, RefMembers::End());
    result_arguments: (Prelude::Result(), first, second) => RefMembers::More(first, RefMembers::More(second, RefMembers::End()));
}

#[k::function(total)]
fn PreludeArmPayload(
    scheme: k::Term<PreludeEnum>,
    index: k::Term<Int>,
    layout: k::Term<TypeRef>,
    inferred: k::Term<TypeRef>,
) -> k::Term<TypeRef>;

k::equations! {
    for PreludeArmPayload;
    option_payload: (Prelude::Option(), 1, Expected::PreludeEnum(Prelude::Option(), RefMembers::More(payload, RefMembers::End())), _) => payload;
    ok_payload: (Prelude::Result(), 0, Expected::PreludeEnum(Prelude::Result(), RefMembers::More(payload, RefMembers::More(_, RefMembers::End()))), _) => payload;
    err_payload: (Prelude::Result(), 1, Expected::PreludeEnum(Prelude::Result(), RefMembers::More(_, RefMembers::More(payload, RefMembers::End()))), _) => payload;
    #[k::equation(owise)]
    unavailable_prelude_payload: (_, _, _, inferred) => inferred;
}

#[k::function(partial)]
fn BindPreludeTupleField(
    inferred: k::Term<VariantBindings>,
    pattern: k::Term<BindingPattern>,
    known: k::Term<TypeRef>,
    layout: k::Term<TypeRef>,
    scheme: k::Term<PreludeEnum>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
    site: k::Term<Int>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindPreludeTupleField;
    #[k::requires(kequal::eq(actual, requested))]
    #[k::requires(set::size(crate::schemes::FreeTypeRepresentatives(known, Types::Substitution(map::empty(), set::empty()))) == 0)]
    closed_prelude_tuple_field: (BoundFields::Unsupported(), pattern, known @ Expected::Product(_), Expected::PreludeEnum(actual, _), requested, scope, PatternContext::Match(), site) =>
        BindTupleVariantFields([pattern], RefMembers::More(
            Expected::Fixed(Resolved(known, Types::Substitution(map::empty(), set::empty()))), RefMembers::End()), 0, site,
            BoundFields::Positional([], scope, PatternContext::Match()));
    #[k::requires(kequal::eq(actual, requested))]
    fixed_prelude_tuple_field: (BoundFields::Unsupported(), pattern, known @ Expected::Fixed(AggregateType::Tuple(_)), Expected::PreludeEnum(actual, _), requested, scope, PatternContext::Match(), site) =>
        BindTupleVariantFields([pattern], RefMembers::More(known, RefMembers::End()), 0, site,
            BoundFields::Positional([], scope, PatternContext::Match()));
    #[k::requires(kequal::eq(actual, requested))]
    #[k::requires(set::size(crate::schemes::FreeTypeRepresentatives(known, Types::Substitution(map::empty(), set::empty()))) == 0)]
    #[k::requires(AllowsClosedNestedPrelude(context))]
    closed_nested_prelude_field: (BoundFields::Unsupported(), pattern, known @ Expected::PreludeEnum(_, _), Expected::PreludeEnum(actual, _), requested, scope, context, site) =>
        BindTupleVariantFields([pattern], RefMembers::More(
            Expected::Fixed(Resolved(known, Types::Substitution(map::empty(), set::empty()))), RefMembers::End()), 0, site,
            BoundFields::Positional([], scope, context));
    #[k::requires(!kequal::eq(actual, requested))]
    wrong_prelude_match_subject: (BoundFields::Unsupported(), _, _, Expected::PreludeEnum(actual, _), requested, _, PatternContext::Match(), _) =>
        BoundFields::Error("enum-scrutinee-mismatch", BindingStep::End());
    #[k::equation(owise)]
    existing_prelude_payload_binding: (inferred, _, _, _, _, _, _, _) => inferred;
}

#[k::function(partial)]
fn AssembleNamedVariantArm(
    bound: k::Term<VariantBindings>,
    index: k::Term<Int>,
    ty: k::Term<TypeRef>,
    body: k::Term<Body>,
    subject: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    id: k::Term<Int>,
    context: k::Term<ProductPatternContext>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

k::equations! {
    for AssembleNamedVariantArm;
    #[k::requires(ChecksVariantSubjectBeforePayload(context))]
    defer_field_error: (BoundFields::Error(reason, checks), _, ty, _, subject, _, _, context, _) =>
        PlannedArm::InvalidVariantPayload(subject, ty, reason, checks, "type-mismatch");
    #[k::requires(map::size(pending) > 0)]
    #[k::requires(ChecksVariantSubjectBeforePayload(context))]
    defer_missing_field: (BoundFields::Ready(pending, _, bound, _, _), _, ty, _, subject, _, _, context, _) =>
        PlannedArm::InvalidVariantPayload(subject, ty, "missing-record-field", FieldPatternChecks(bound, BindingStep::End()), "type-mismatch");
    #[k::equation(owise)]
    assemble_named_payload: (bound, index, ty, body, subject, result, id, _, rest) =>
        AssembleVariantArm(bound, index, ty, body, subject, result, id, rest, "type-mismatch");
}

#[k::function(total)]
fn ChecksVariantSubjectBeforePayload(context: k::Term<ProductPatternContext>) -> k::Term<Bool>;

k::equations! {
    for ChecksVariantSubjectBeforePayload;
    match_arm: (PatternContext::Match()) => true;
    binding: (PatternContext::Let(_, _)) => true;
    binding_with_fallback: (PatternContext::VariantLetElse(_, _)) => true;
    #[k::equation(owise)]
    other_context: (_) => false;
}

#[k::function(partial)]
fn AssemblePositionalVariantArm(
    bound: k::Term<VariantBindings>,
    index: k::Term<Int>,
    ty: k::Term<TypeRef>,
    body: k::Term<Body>,
    scrutinee: k::Term<TypeRef>,
    result: k::Term<BodyDestination>,
    id: k::Term<Int>,
    context: k::Term<ProductPatternContext>,
    rest: k::Term<ArmPlan>,
) -> k::Term<ArmPlan>;

k::equations! {
    for AssemblePositionalVariantArm;
    #[k::requires(ChecksVariantSubjectBeforePayload(context))]
    defer_positional_payload_error: (BoundFields::Error(reason, checks), _, ty, _, subject, _, _, context, _) =>
        PlannedArm::InvalidVariantPayload(subject, ty, reason, checks, "enum-scrutinee-mismatch");
    #[k::equation(owise)]
    assemble_payload: (bound, index, ty, body, subject, result, id, _, rest) =>
        AssembleVariantArm(bound, index, ty, body, subject, result, id, rest, "enum-scrutinee-mismatch");
}

k::equations! {
    for AssembleVariantArm;
    #[k::requires(map::size(pending) == 0)]
    all_named_fields: (BoundFields::Ready(pending, _, bindings, scope, context), index, ty, body, scrutinee, result, id, rest, subject_error) =>
        AssembleVariantArm(BoundFields::Positional(bindings, scope, context), index, ty, body, scrutinee, result, id, rest, subject_error);
    #[k::requires(map::size(pending) > 0)]
    missing_named_field: (BoundFields::Ready(pending, _, _, _, _), _, _, _, _, _, _, _, _) => PlannedArm::Invalid("missing-record-field");
    positional_fields: (BoundFields::Positional(bindings, scope, context), index, ty, body, scrutinee, result, id, rest, subject_error) =>
        PlannedArm::Variant(scrutinee, ty, index, bindings, CheckVariantPayload(context, bindings, PlanBody(body, result, scope, id)), rest, subject_error);
    invalid_named_field: (BoundFields::Error(reason, _), _, _, _, _, _, _, _, _) => PlannedArm::Invalid(reason);
    unsupported_field_pattern: (BoundFields::Unsupported(), _, _, _, _, _, _, _, _) => PlannedArm::Unsupported();
}

#[k::function(partial)]
fn CheckVariantPayload(
    context: k::Term<ProductPatternContext>,
    fields: k::Term<List<PlannedVariantBinding>>,
    body: k::Term<Plan>,
) -> k::Term<Plan>;

k::equations! {
    for CheckVariantPayload;
    literal_payload_constraints: (PatternContext::VariantLetElse(_, _), fields, body) =>
        ApplyBindingSteps(VariantPayloadSteps(fields, BindingStep::End()), body);
    match_payload_constraints: (PatternContext::Match(), fields, body) =>
        ApplyBindingSteps(VariantPayloadSteps(fields, BindingStep::End()), body);
    #[k::equation(owise)]
    irrefutable_payload: (_, _, body) => body;
}

#[k::function(partial, internal)]
pub fn VariantPayloadSteps(
    fields: k::Term<List<PlannedVariantBinding>>,
    steps: k::Term<PatternSteps>,
) -> k::Term<PatternSteps>;

k::equations! {
    for VariantPayloadSteps;
    check_payload_unit: ([FieldSlot::UnitConstraint(_, ty), rest @ ..], steps) =>
        VariantPayloadSteps(rest, BindingStep::Check(ty, Expected::Fixed(AggregateType::Unit()), steps));
    check_payload_boolean: ([FieldSlot::Boolean(_, slot, ty, value), rest @ ..], steps) =>
        VariantPayloadSteps(rest, BindingStep::TestBoolean(BindingPlace::Local(slot), ty, value, steps));
    check_payload_integer: ([FieldSlot::Integer(_, slot, ty, literal), rest @ ..], steps) =>
        VariantPayloadSteps(rest, BindingStep::TestInteger(BindingPlace::Local(slot), ty, literal, steps));
    check_nested_payload: ([FieldSlot::Nested(_, _, _, _, children, checks), rest @ ..], steps) =>
        VariantPayloadSteps(rest, VariantPayloadSteps(children, AppendPayloadSteps(checks, steps)));
    project_product_payload: ([FieldSlot::ProjectedProduct(_, _, _, product_steps), rest @ ..], steps) =>
        VariantPayloadSteps(rest, AppendPayloadSteps(product_steps, steps));
    project_checked_tuple_payload: ([FieldSlot::ProjectedTuple(_, _, _, _, tuple_steps), rest @ ..], steps) =>
        VariantPayloadSteps(rest, AppendPayloadSteps(tuple_steps, steps));
    project_record_payload: ([FieldSlot::ProjectedRecord(_, _, _, _, _, record_steps), rest @ ..], steps) =>
        VariantPayloadSteps(rest, AppendPayloadSteps(record_steps, steps));
    enter_payload_binding: ([FieldSlot::Field(_, slot, ty), rest @ ..], steps) =>
        VariantPayloadSteps(rest, BindingStep::LexicalSlot(slot, ty, steps));
    all_payload_literals: ([], steps) => steps;
}

#[k::function(partial)]
fn AppendPayloadSteps(
    current: k::Term<PatternSteps>,
    previous: k::Term<PatternSteps>,
) -> k::Term<PatternSteps>;

k::equations! {
    for AppendPayloadSteps;
    copy_projected_name: (BindingStep::Copy(slot, place, ty, rest), previous) =>
        BindingStep::Copy(slot, place, ty, AppendPayloadSteps(rest, previous));
    append_lexical_field: (BindingStep::LexicalSlot(slot, ty, rest), previous) =>
        BindingStep::LexicalSlot(slot, ty, AppendPayloadSteps(rest, previous));
    check_projected_type: (BindingStep::Check(actual, expected, rest), previous) =>
        BindingStep::Check(actual, expected, AppendPayloadSteps(rest, previous));
    check_projected_variant_type: (BindingStep::CheckVariant(actual, expected, reason, rest), previous) =>
        BindingStep::CheckVariant(actual, expected, reason, AppendPayloadSteps(rest, previous));
    test_projected_boolean: (BindingStep::TestBoolean(place, ty, value, rest), previous) =>
        BindingStep::TestBoolean(place, ty, value, AppendPayloadSteps(rest, previous));
    test_projected_integer: (BindingStep::TestInteger(place, ty, literal, rest), previous) =>
        BindingStep::TestInteger(place, ty, literal, AppendPayloadSteps(rest, previous));
    append_variant_guard: (BindingStep::TestVariant(place, ty, tag, count, fields, rest), previous) =>
        BindingStep::TestVariant(place, ty, tag, count, fields, AppendPayloadSteps(rest, previous));
    append_literal_check: (BindingStep::CheckLiteral(literal, rest), previous) =>
        BindingStep::CheckLiteral(literal, AppendPayloadSteps(rest, previous));
    completed_projected_steps: (BindingStep::End(), previous) => previous;
}

// Keep type checks in source order when structural binding cannot finish.
// These steps do not require projections or runtime locals.
#[k::function(partial, internal)]
pub fn FieldPatternChecks(
    fields: k::Term<List<PlannedVariantBinding>>,
    previous: k::Term<PatternSteps>,
) -> k::Term<PatternSteps>;

k::equations! {
    for FieldPatternChecks;
    check_field_unit_type: ([FieldSlot::UnitConstraint(_, ty), rest @ ..], previous) =>
        FieldPatternChecks(rest, BindingStep::Check(ty, Expected::Fixed(AggregateType::Unit()), previous));
    check_field_boolean_type: ([FieldSlot::Boolean(_, _, ty, _), rest @ ..], previous) =>
        FieldPatternChecks(rest, BindingStep::Check(ty, Expected::Fixed(starstream_syntax::Type::Bool()), previous));
    check_field_integer_type: ([FieldSlot::Integer(_, _, _, literal), rest @ ..], previous) =>
        FieldPatternChecks(rest, BindingStep::CheckLiteral(literal, previous));
    check_relative_children: ([FieldSlot::Product(_, _, children), rest @ ..], previous) =>
        FieldPatternChecks(rest, FieldPatternChecks(children, previous));
    check_record_children: ([FieldSlot::RecordProduct(_, _, _, children), rest @ ..], previous) =>
        FieldPatternChecks(rest, FieldPatternChecks(children, previous));
    check_variant_children: ([FieldSlot::Nested(_, _, _, _, children, checks), rest @ ..], previous) =>
        FieldPatternChecks(rest, FieldPatternChecks(children, ProjectedPatternChecks(checks, previous)));
    check_projected_children: ([FieldSlot::ProjectedProduct(_, _, _, steps), rest @ ..], previous) =>
        FieldPatternChecks(rest, ProjectedPatternChecks(steps, previous));
    check_projected_tuple_children: ([FieldSlot::ProjectedTuple(_, _, _, children, _), rest @ ..], previous) =>
        FieldPatternChecks(rest, FieldPatternChecks(children, previous));
    check_projected_record_children: ([FieldSlot::ProjectedRecord(_, _, _, _, _, steps), rest @ ..], previous) =>
        FieldPatternChecks(rest, ProjectedPatternChecks(steps, previous));
    ignore_field_binding: ([FieldSlot::Field(_, _, _), rest @ ..], previous) =>
        FieldPatternChecks(rest, previous);
    all_field_checks: ([], previous) => previous;
}

#[k::function(partial)]
fn ProjectedPatternChecks(
    steps: k::Term<PatternSteps>,
    previous: k::Term<PatternSteps>,
) -> k::Term<PatternSteps>;

k::equations! {
    for ProjectedPatternChecks;
    ignore_bound_projection: (BindingStep::Copy(_, _, _, rest), previous) =>
        ProjectedPatternChecks(rest, previous);
    ignore_lexical_slot_check: (BindingStep::LexicalSlot(_, _, rest), previous) =>
        ProjectedPatternChecks(rest, previous);
    keep_projection_constraint: (BindingStep::Check(actual, expected, rest), previous) =>
        BindingStep::Check(actual, expected, ProjectedPatternChecks(rest, previous));
    keep_projected_variant_constraint: (BindingStep::CheckVariant(actual, expected, reason, rest), previous) =>
        BindingStep::CheckVariant(actual, expected, reason, ProjectedPatternChecks(rest, previous));
    keep_boolean_constraint: (BindingStep::TestBoolean(_, ty, _, rest), previous) =>
        BindingStep::Check(ty, Expected::Fixed(starstream_syntax::Type::Bool()), ProjectedPatternChecks(rest, previous));
    keep_integer_constraint: (BindingStep::TestInteger(_, _, literal, rest), previous) =>
        BindingStep::CheckLiteral(literal, ProjectedPatternChecks(rest, previous));
    check_projected_variant_payload: (BindingStep::TestVariant(_, _, _, _, fields, rest), previous) =>
        FieldPatternChecks(fields, ProjectedPatternChecks(rest, previous));
    keep_literal_constraint: (BindingStep::CheckLiteral(literal, rest), previous) =>
        BindingStep::CheckLiteral(literal, ProjectedPatternChecks(rest, previous));
    all_projection_checks: (BindingStep::End(), previous) => previous;
}

#[k::function(partial)]
fn PreserveCompletedFieldChecks(
    state: k::Term<VariantBindings>,
    completed: k::Term<List<PlannedVariantBinding>>,
) -> k::Term<VariantBindings>;

k::equations! {
    for PreserveCompletedFieldChecks;
    failed_field: (BoundFields::Error(reason, checks), completed) =>
        BoundFields::Error(reason, AppendPayloadSteps(checks, FieldPatternChecks(completed, BindingStep::End())));
    #[k::equation(owise)]
    binding_state: (state, _) => state;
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
    fields: k::Term<List<BindingPattern>>,
    types: k::Term<TypeRefs>,
    index: k::Term<Int>,
    slot: k::Term<Int>,
    state: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

#[k::function(partial, internal)]
pub fn BindVariantField(
    field: k::Term<BindingPattern>,
    ty: k::Term<TypeRef>,
    index: k::Term<Int>,
    slot: k::Term<Int>,
    state: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindTupleVariantFields;
    next_tuple_field: ([field, rest @ ..], RefMembers::More(ty, types),
            index, slot, state @ BoundFields::Positional(completed, _, _)) =>
        BindTupleVariantFields(rest, types, index + 1, Child(slot, 2),
            PreserveCompletedFieldChecks(BindVariantField(field, ty, index, slot, state), completed));
    all_tuple_fields: ([], RefMembers::End(), _, _, state @ BoundFields::Positional(_, _, _)) =>
        state;
    prior_tuple_error: (_, _, _, _, error @ BoundFields::Error(_, _)) => error;
    prior_unsupported_tuple_field: (_, _, _, _, BoundFields::Unsupported()) => BoundFields::Unsupported();
}

#[k::equation]
#[k::requires(string::eq(IdentifierText(name), "_"))]
fn ignore_variant_field(
    name: SourceIdentifier,
    state: VariantBindings,
    k::term![BindVariantField(name, _, _, _, state)]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    state
}

#[k::equation]
#[k::requires(string::ne(IdentifierText(name), "_"))]
#[k::requires(!set::contains(IdentifierText(name), declared))]
fn bind_variant_field_name(
    name: SourceIdentifier,
    ty: TypeRef,
    index: Int,
    slot: Int,
    bindings: List,
    visible: Map,
    declared: Set,
    context: ProductPatternContext,
    k::term![BindVariantField(
        name,
        ty,
        index,
        slot,
        BoundFields::Positional(bindings, Lexical::Scope(visible, declared), context)
    )]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BoundFields::Positional(
        list::concat(bindings, list::item(FieldSlot::Field(index, slot, ty))),
        Lexical::Scope(
            map::update(
                visible,
                IdentifierText(name),
                BoundName::Bound(
                    LocalPlace(PatternPublic(context), slot),
                    ty,
                    PatternMutable(context),
                ),
            ),
            set::union(declared, set::item(IdentifierText(name))),
        ),
        context,
    )
}

#[k::equation]
#[k::requires(string::ne(IdentifierText(name), "_"))]
#[k::requires(set::contains(IdentifierText(name), declared))]
fn reject_duplicate_variant_field_name(
    name: SourceIdentifier,
    declared: Set,
    k::term![BindVariantField(
        name,
        _,
        _,
        _,
        BoundFields::Positional(_, Lexical::Scope(_, declared), _)
    )]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BoundFields::Error("duplicate-local", BindingStep::End())
}

#[k::function(total)]
fn IsOrdinaryRecordPattern(context: k::Term<ProductPatternContext>) -> k::Term<Bool>;

k::equations! {
    for IsOrdinaryRecordPattern;
    ordinary_record_binding: (PatternContext::RecordBinding(_, _)) => true;
    ordinary_record_let_else: (PatternContext::LetElse(_, _)) => true;
    #[k::equation(owise)]
    other_pattern_context: (_) => false;
}

#[k::function(total)]
fn AllowsNamedFieldTests(context: k::Term<ProductPatternContext>) -> k::Term<Bool>;

k::equations! {
    for AllowsNamedFieldTests;
    variant_payload_field_test: (PatternContext::VariantLetElse(_, _)) => true;
    #[k::equation(owise)]
    ordinary_record_field_test: (context) => IsOrdinaryRecordPattern(context);
}

#[k::function(total)]
fn AllowsScalarPayloadTests(
    context: k::Term<ProductPatternContext>,
    ty: k::Term<TypeRef>,
) -> k::Term<Bool>;

k::equations! {
    for AllowsScalarPayloadTests;
    fixed_enum_match_payload: (PatternContext::Match(), Expected::Fixed(_)) => true;
    inferred_enum_match_payload: (PatternContext::Match(), Expected::Inferred(_)) => true;
    #[k::equation(owise)]
    existing_named_field_context: (context, _) => AllowsNamedFieldTests(context);
}

#[k::equation]
#[k::requires(IsOrdinaryRecordPattern(context) || kequal::eq(context, PatternContext::Match()))]
fn constrain_unit_payload(
    unit: UnitExpr,
    ty: TypeRef,
    index: Int,
    bindings: List,
    scope: crate::plan::Scope,
    context: ProductPatternContext,
    k::term![BindVariantField(
        unit,
        ty,
        index,
        _,
        BoundFields::Positional(bindings, scope, context)
    )]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BoundFields::Positional(
        list::concat(bindings, list::item(FieldSlot::UnitConstraint(index, ty))),
        scope,
        context,
    )
}

#[k::equation]
#[k::requires(AllowsScalarPayloadTests(context, ty))]
fn test_named_boolean_field(
    value: Bool,
    ty: TypeRef,
    index: Int,
    slot: Int,
    bindings: List,
    scope: crate::plan::Scope,
    context: ProductPatternContext,
    k::term![BindVariantField(
        value,
        ty,
        index,
        slot,
        BoundFields::Positional(bindings, scope, context)
    )]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BoundFields::Positional(
        list::concat(
            bindings,
            list::item(FieldSlot::Boolean(index, slot, ty, value)),
        ),
        scope,
        context,
    )
}

#[k::equation]
#[k::requires(value >= 0)]
#[k::requires(AllowsScalarPayloadTests(context, ty))]
fn test_named_decimal_field(
    value: Int,
    ty: TypeRef,
    index: Int,
    slot: Int,
    bindings: List,
    scope: crate::plan::Scope,
    context: ProductPatternContext,
    k::term![BindVariantField(
        value,
        ty,
        index,
        slot,
        BoundFields::Positional(bindings, scope, context)
    )]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BoundFields::Positional(
        list::concat(
            bindings,
            list::item(FieldSlot::Integer(
                index,
                slot,
                ty,
                crate::control::PlanPatternLiteral(value, ty),
            )),
        ),
        scope,
        context,
    )
}

#[k::equation]
#[k::requires(AllowsScalarPayloadTests(context, ty))]
fn test_named_radix_field(
    value: RadixInteger,
    ty: TypeRef,
    index: Int,
    slot: Int,
    bindings: List,
    scope: crate::plan::Scope,
    context: ProductPatternContext,
    k::term![BindVariantField(
        value,
        ty,
        index,
        slot,
        BoundFields::Positional(bindings, scope, context)
    )]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BoundFields::Positional(
        list::concat(
            bindings,
            list::item(FieldSlot::Integer(
                index,
                slot,
                ty,
                crate::control::PlanPatternLiteral(value, ty),
            )),
        ),
        scope,
        context,
    )
}

k::equations! {
    for BindVariantField;
    #[k::equation(owise)]
    unsupported_variant_field_pattern: (_, _, _, _, _) => BoundFields::Unsupported();
}

#[k::function(partial, internal)]
pub fn VariantFieldSlots(
    fields: k::Term<List<RecordField>>,
    index: k::Term<Int>,
    slot: k::Term<Int>,
) -> k::Term<Map<string::String, PlannedVariantBinding>>;

#[k::function(total, internal)]
pub fn AddVariantFieldSlot(
    field: k::Term<RecordField>,
    index: k::Term<Int>,
    slot: k::Term<Int>,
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
pub fn BindRecordPattern(
    pattern: k::Term<StructuredBindingPattern>,
    state: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindRecordPattern;
    record_pattern_fields: (Structure::RecordPattern(_, fields), state) => BindFields(fields, state);
    empty_record_pattern: (Structure::EmptyRecordPattern(_), state) => state;
}

#[k::function(partial, internal)]
pub fn BindFields(
    fields: k::Term<PatternFields>,
    state: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

#[k::function(partial, internal)]
pub fn BindField(
    field: k::Term<PatternField>,
    state: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

#[k::function(partial, internal)]
pub fn BindLabeledField(
    label: k::Term<string::String>,
    pattern: k::Term<BindingPattern>,
    state: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

#[k::function(partial, internal)]
pub fn ConsumeLabeledField(
    field: k::Term<PlannedVariantBinding>,
    label: k::Term<string::String>,
    pattern: k::Term<BindingPattern>,
    state: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

#[k::function(partial, internal)]
pub fn ContinueRecordPattern(
    pending: k::Term<Map<string::String, PlannedVariantBinding>>,
    seen: k::Term<Set<string::String>>,
    bound: k::Term<VariantBindings>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindFields;
    next_binding: (PatternFieldList::MorePatternFields(field, rest), state) => BindFields(rest, BindField(field, state));
    trailing_binding: (PatternFieldList::TrailingPatternField(field), state) => BindField(field, state);
}

#[k::equation]
fn last_binding(
    field: PatternField,
    state: VariantBindings,
    k::term![BindFields(field, state)]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BindField(field, state)
}

k::equations! {
    for BindField;
    bind_shorthand: (SourceField::FieldShorthand(name), state @ BoundFields::Ready(_, _, _, _, _)) =>
        BindLabeledField(IdentifierText(name), name, state);
    bind_explicit_pattern: (SourceField::FieldPattern(name, pattern), state @ BoundFields::Ready(_, _, _, _, _)) =>
        BindLabeledField(IdentifierText(name), pattern, state);
    earlier_field_error: (_, error @ BoundFields::Error(_, _)) => error;
    earlier_unsupported_field: (_, BoundFields::Unsupported()) => BoundFields::Unsupported();
}

k::equations! {
    for BindLabeledField;
    #[k::requires(set::contains(label, seen))]
    repeated_label: (label, _, BoundFields::Ready(_, seen, bindings, _, _)) =>
        BoundFields::Error("duplicate-record-field", FieldPatternChecks(bindings, BindingStep::End()));
    #[k::requires(!set::contains(label, seen))]
    #[k::requires(map::in_keys(label, pending))]
    known_label: (label, pattern, state @ BoundFields::Ready(pending, seen, _, _, _)) =>
        ConsumeLabeledField(map::get(pending, label), label, pattern, state);
    #[k::requires(!set::contains(label, seen))]
    #[k::requires(!map::in_keys(label, pending))]
    unknown_label: (label, _, BoundFields::Ready(pending, seen, bindings, _, _)) =>
        BoundFields::Error("unknown-record-field", FieldPatternChecks(bindings, BindingStep::End()));
}

k::equations! {
    for ConsumeLabeledField;
    matched_field: (FieldSlot::Field(index, slot, ty), label, pattern, BoundFields::Ready(pending, seen, bindings, scope, context)) =>
        ContinueRecordPattern(map::remove(pending, label), set::union(seen, set::item(label)),
            PreserveCompletedFieldChecks(
                BindVariantField(pattern, ty, index, slot, BoundFields::Positional(bindings, scope, context)), bindings));
}

k::equations! {
    for ContinueRecordPattern;
    consumed_field: (pending, seen, BoundFields::Positional(bindings, scope, context)) => BoundFields::Ready(pending, seen, bindings, scope, context);
    #[k::equation(owise)]
    prior_field_failure: (_, _, state) => state;
}

// Match each nested constructor against the declared payload type. Its field
// slots stay branch-local, but the names enter the enclosing arm's scope.
#[k::equation]
fn bind_nested_unit(
    name: starstream_syntax::QualifiedName,
    ty: TypeRef,
    field: Int,
    slot: Int,
    bindings: List,
    visible: Map,
    declared: Set,
    context: ProductPatternContext,
    k::term![BindVariantField(
        name,
        ty,
        field,
        slot,
        BoundFields::Positional(bindings, Lexical::Scope(visible, declared), context)
    )]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BindNestedVariant(
        SelectVariant(name, visible),
        Nested::Unit(),
        ty,
        field,
        slot,
        bindings,
        Lexical::Scope(visible, declared),
        context,
    )
}

#[k::equation]
fn bind_nested_payload(
    pattern: StructuredBindingPattern,
    ty: TypeRef,
    field: Int,
    slot: Int,
    bindings: List,
    visible: Map,
    declared: Set,
    context: ProductPatternContext,
    k::term![BindVariantField(
        pattern,
        ty,
        field,
        slot,
        BoundFields::Positional(bindings, Lexical::Scope(visible, declared), context)
    )]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BindNestedPayload(
        pattern,
        ty,
        field,
        slot,
        bindings,
        Lexical::Scope(visible, declared),
        visible,
        context,
    )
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
    pattern: k::Term<StructuredBindingPattern>,
    ty: k::Term<TypeRef>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    scope: k::Term<crate::plan::Scope>,
    visible: k::Term<Map<BindingName, Binding>>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindNestedPayload;
    nested_tuple: (Structure::NamedTuplePattern(name, fields), ty, field, slot, bindings, scope, visible, context) =>
        BindNestedVariant(SelectVariant(name, visible), Nested::Tuple(TuplePatternFields(fields)), ty, field, slot, bindings, scope, context);
    nested_empty_tuple: (Structure::EmptyNamedTuplePattern(name), ty, field, slot, bindings, scope, visible, context) =>
        BindNestedVariant(SelectVariant(name, visible), Nested::Tuple([]), ty, field, slot, bindings, scope, context);
    nested_record: (pattern @ Structure::RecordPattern(name, _), ty, field, slot, bindings, scope, visible, context) =>
        BindNestedNamedRecord(crate::record::RecordPatternType(name, visible), name,
            pattern, crate::record::WrittenRecordName(name), ty, field, slot, bindings, scope, context);
    nested_empty_record: (pattern @ Structure::EmptyRecordPattern(name), ty, field, slot, bindings, scope, visible, context) =>
        BindNestedNamedRecord(crate::record::RecordPatternType(name, visible), name,
            pattern, crate::record::WrittenRecordName(name), ty, field, slot, bindings, scope, context);
    #[k::equation(owise)]
    unsupported_nested_payload: (_, _, _, _, _, _, _, _) => BoundFields::Unsupported();
}

#[k::equation]
#[k::requires(AllowsNamedFieldTests(context))]
fn bind_anonymous_tuple_field(
    pattern: TuplePattern,
    ty: TypeRef,
    field: Int,
    slot: Int,
    bindings: List,
    scope: crate::plan::Scope,
    context: ProductPatternContext,
    k::term![BindNestedPayload(
        pattern,
        ty,
        field,
        slot,
        bindings,
        scope,
        _,
        context
    )]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BindAnonymousPayloadTuple(pattern, ty, field, slot, bindings, scope, context)
}

#[k::function(partial)]
fn BindAnonymousPayloadTuple(
    pattern: k::Term<TuplePattern>,
    ty: k::Term<TypeRef>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindAnonymousPayloadTuple;
    // Keep a shape constraint on the original payload variable. It may be solved
    // from the subject, or from the product pattern and its literal constraints.
    inferred_payload_tuple: (pattern, ty @ Expected::Inferred(_), field, slot, bindings,
            scope, context @ PatternContext::VariantLetElse(_, _)) =>
        BindProjectedPayloadTuple(pattern, ty, field, slot, bindings, scope, context);
    #[k::equation(owise)]
    known_payload_tuple: (pattern, ty, field, slot, bindings, scope, context) =>
        BindNestedTuple(AnonymousTupleFields(pattern), ty, field, slot, bindings, scope, context);
}

#[k::equation]
fn bind_let_payload_tuple(
    pattern: TuplePattern,
    ty: TypeRef,
    field: Int,
    slot: Int,
    bindings: List,
    scope: crate::plan::Scope,
    mutable: Bool,
    public: Bool,
    k::term![BindNestedPayload(
        pattern,
        ty,
        field,
        slot,
        bindings,
        scope,
        _,
        PatternContext::Let(mutable, public)
    )]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    let context = PatternContext::Let(mutable, public);
    BindClosedProjectedTuple(
        BindProjectedPayloadTuple(pattern, ty, field, slot, bindings, scope, context),
        pattern,
        ty,
        field,
        slot,
        bindings,
        scope,
        context,
    )
}

#[k::equation]
fn bind_fixed_match_payload_tuple(
    pattern: TuplePattern,
    ty: ValueType,
    field: Int,
    slot: Int,
    bindings: List,
    scope: crate::plan::Scope,
    k::term![BindNestedPayload(
        pattern,
        Expected::Fixed(ty),
        field,
        slot,
        bindings,
        scope,
        _,
        PatternContext::Match()
    )]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    let context = PatternContext::Match();
    BindClosedProjectedTuple(
        BindProjectedPayloadTuple(
            pattern,
            Expected::Fixed(ty),
            field,
            slot,
            bindings,
            scope,
            context,
        ),
        pattern,
        Expected::Fixed(ty),
        field,
        slot,
        bindings,
        scope,
        context,
    )
}

#[k::equation]
fn bind_inferred_match_payload_tuple(
    pattern: TuplePattern,
    variable: Int,
    field: Int,
    slot: Int,
    bindings: List,
    scope: crate::plan::Scope,
    k::term![BindNestedPayload(
        pattern,
        Expected::Inferred(variable),
        field,
        slot,
        bindings,
        scope,
        _,
        PatternContext::Match()
    )]: k::Term<VariantBindings>,
) -> k::Term<VariantBindings> {
    BindProjectedPayloadTuple(
        pattern,
        Expected::Inferred(variable),
        field,
        slot,
        bindings,
        scope,
        PatternContext::Match(),
    )
}

// Scalar product patterns retain their inferred constraints. When a member
// names a constructor, bind against its closed layout and preserve the member
// plans so coverage can discriminate nominal records and variant tags.
#[k::function(partial)]
fn BindClosedProjectedTuple(
    product: k::Term<VariantBindings>,
    pattern: k::Term<TuplePattern>,
    ty: k::Term<TypeRef>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

#[k::function(partial)]
fn FinishClosedProjectedTuple(
    children: k::Term<VariantBindings>,
    ty: k::Term<TypeRef>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

#[k::function(partial)]
fn ProjectClosedTuple(
    state: k::Term<PatternState>,
    children: k::Term<List<PlannedVariantBinding>>,
    ty: k::Term<TypeRef>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindClosedProjectedTuple;
    bind_tuple_constructors: (BoundFields::Unsupported(), pattern,
            ty @ Expected::Fixed(AggregateType::Tuple(members)), field, slot, bindings, scope, context) =>
        FinishClosedProjectedTuple(BindClosedTupleMembers(AnonymousTupleFields(pattern), members, Child(slot, 1), scope, context),
            ty, field, slot, bindings, context);
    #[k::equation(owise)]
    existing_tuple_plan: (product, _, _, _, _, _, _, _) => product;
}

#[k::function(partial)]
fn BindClosedTupleMembers(
    fields: k::Term<List<BindingPattern>>,
    members: k::Term<starstream_typed_ast::value_type::ValueTypes>,
    seed: k::Term<Int>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindClosedTupleMembers;
    #[k::requires(list::size(fields) == list::size(VariantParameterTypes(members)))]
    checked_tuple_members: (fields, members, seed, scope, context) =>
        BindTupleVariantFields(fields, Shape(members), 0, seed,
            BoundFields::Positional([], scope, PatternContext::RecordBinding(PatternMutable(context), PatternPublic(context))));
    #[k::requires(list::size(fields) != list::size(VariantParameterTypes(members)))]
    closed_tuple_member_count: (fields, members, _, _, _) => BoundFields::Error("tuple-pattern-shape", BindingStep::End());
}

#[k::function(partial, internal)]
pub fn BindOrdinaryClosedTuple(
    pattern: k::Term<TuplePattern>,
    layout: k::Term<ValueType>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
    slot: k::Term<Int>,
    id: k::Term<Int>,
) -> k::Term<PatternState>;

#[k::function(partial)]
fn OrdinaryClosedTupleSteps(
    bound: k::Term<VariantBindings>,
    ty: k::Term<TypeRef>,
    slot: k::Term<Int>,
) -> k::Term<PatternState>;

k::equations! {
    for BindOrdinaryClosedTuple;
    tuple_subject: (pattern, layout @ AggregateType::Tuple(members), scope, context, slot, id) =>
        OrdinaryClosedTupleSteps(BindClosedTupleMembers(AnonymousTupleFields(pattern), members, Child(id, 1), scope, context),
            Expected::Fixed(layout), slot);
    #[k::equation(owise)]
    non_tuple_subject_shape: (_, _, _, _, _, _) => BindingState::Error("tuple-pattern-shape");
}

k::equations! {
    for OrdinaryClosedTupleSteps;
    ordinary_closed_members: (BoundFields::Positional(children, scope, _), ty, slot) =>
        crate::record::ProductFieldSteps(children, ty, BindingPlace::Local(slot), BindingState::Ready(scope, BindingStep::End()), true);
    ordinary_closed_member_error: (BoundFields::Error(reason, checks), _, _) =>
        BindingState::ErrorAfterChecks(reason, checks);
    unsupported_ordinary_closed_members: (BoundFields::Unsupported(), _, _) => BindingState::Unsupported();
}

k::equations! {
    for FinishClosedProjectedTuple;
    project_closed_members: (BoundFields::Positional(children, scope, _), ty, field, slot, bindings, context) =>
        ProjectClosedTuple(crate::record::ProductFieldSteps(children, ty, BindingPlace::Local(slot),
            BindingState::Ready(scope, BindingStep::End()), true), children, ty, field, slot, bindings, context);
    closed_tuple_field_error: (error @ BoundFields::Error(_, _), _, _, _, _, _) => error;
    unsupported_closed_tuple_field: (BoundFields::Unsupported(), _, _, _, _, _) => BoundFields::Unsupported();
}

k::equations! {
    for ProjectClosedTuple;
    resolved_closed_tuple: (BindingState::Ready(scope, steps), children, ty, field, slot, bindings, context) =>
        BoundFields::Positional(list::concat(bindings, list::item(FieldSlot::ProjectedTuple(field, slot, ty, children, steps))),
            scope, context);
    #[k::equation(owise)]
    unresolved_closed_tuple: (state, _, ty, field, slot, bindings, context) =>
        FinishProjectedTuple(state, field, slot, ty, bindings, context);
}

#[k::function(partial)]
fn BindProjectedPayloadTuple(
    pattern: k::Term<TuplePattern>,
    ty: k::Term<TypeRef>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings> {
    let product_context = PatternContext::LetElse(PatternMutable(context), PatternPublic(context));
    FinishProjectedTuple(
        crate::product::BindProduct(
            pattern,
            ty,
            BindingPlace::Local(slot),
            product_context,
            BindingState::Ready(scope, BindingStep::End()),
            Child(slot, 1),
        ),
        field,
        slot,
        ty,
        bindings,
        context,
    )
}

#[k::function(partial)]
fn AnonymousTupleFields(pattern: k::Term<TuplePattern>) -> k::Term<List<BindingPattern>>;

#[k::function(partial)]
fn AnonymousTupleTail(tail: k::Term<BindingElements>) -> k::Term<List<BindingPattern>>;

k::equations! {
    for AnonymousTupleFields;
    tuple_fields: (TuplePatternSyntax::Tuple(first, rest)) =>
        list::concat(list::item(first), AnonymousTupleTail(rest));
}

k::equations! {
    for AnonymousTupleTail;
    more_bound_fields: (BindingItems::More(member, rest)) => list::concat(list::item(member), AnonymousTupleTail(rest));
    last_bound_field_with_comma: (BindingItems::Trailing(member)) => list::item(member);
}

#[k::equation]
fn last_bound_field(
    member: BindingPattern,
    k::term![AnonymousTupleTail(member)]: k::Term<List>,
) -> k::Term<List> {
    list::item(member)
}

#[k::function(partial)]
fn BindNestedTuple(
    fields: k::Term<List<BindingPattern>>,
    ty: k::Term<TypeRef>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindNestedTuple;
    #[k::requires(list::size(fields) == list::size(VariantParameterTypes(members)))]
    fixed_nested_tuple: (fields, ty @ Expected::Fixed(AggregateType::Tuple(members)), field, slot, bindings, scope, context) =>
        FinishNestedTuple(BindTupleVariantFields(fields, Shape(members), 0, Child(slot, 1),
            BoundFields::Positional([], scope, NestedTupleChildContext(context))), field, slot, ty, bindings, context);
    #[k::equation(owise)]
    wrong_nested_tuple_shape: (_, _, _, _, _, _, _) => BoundFields::Error("tuple-pattern-shape", BindingStep::End());
}

#[k::function(total)]
fn NestedTupleChildContext(
    context: k::Term<ProductPatternContext>,
) -> k::Term<ProductPatternContext>;

k::equations! {
    for NestedTupleChildContext;
    // Deeper tuple paths project from this tuple's slot, which belongs to the variant.
    relative_projected_child: (PatternContext::VariantLetElse(mutable, public)) => PatternContext::LetElse(mutable, public);
    #[k::equation(owise)]
    ordinary_product_child: (context) => context;
}

#[k::function(partial)]
fn FinishNestedTuple(
    children: k::Term<VariantBindings>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    ty: k::Term<TypeRef>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for FinishNestedTuple;
    projected_variant_tuple: (BoundFields::Positional(children, scope, _),
            field, slot, ty, bindings, context @ PatternContext::VariantLetElse(_, _)) =>
        ProjectClosedTuple(crate::record::ProductFieldSteps(children, ty, BindingPlace::Local(slot),
            BindingState::Ready(scope, BindingStep::End()), true), children, ty, field, slot, bindings, context);
    #[k::equation(owise)]
    ordinary_tuple_fields: (children, field, _, ty, bindings, _) =>
        FinishNestedProduct(children, field, ty, bindings, RecordPatternName::Anonymous());
}

#[k::function(partial)]
fn FinishProjectedTuple(
    state: k::Term<PatternState>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    ty: k::Term<TypeRef>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for FinishProjectedTuple;
    resolved_projected_tuple: (BindingState::Ready(scope, steps), field, slot, ty, bindings, context) =>
        BoundFields::Positional(list::concat(bindings, list::item(FieldSlot::ProjectedProduct(field, slot, ty, steps))), scope, context);
    invalid_projected_tuple: (BindingState::Error(reason), _, _, _, _, _) => BoundFields::Error(reason, BindingStep::End());
    invalid_projected_tuple_after_checks: (BindingState::ErrorAfterChecks(reason, checks), _, _, _, _, _) =>
        BoundFields::Error(reason, ProjectedPatternChecks(checks, BindingStep::End()));
    unsupported_projected_tuple: (BindingState::Unsupported(), _, _, _, _, _) => BoundFields::Unsupported();
}

#[k::function(partial)]
fn BindNestedNamedRecord(
    shape: k::Term<crate::annotations::AnnotationResolution>,
    name: k::Term<ScopedName>,
    pattern: k::Term<StructuredBindingPattern>,
    written: k::Term<string::String>,
    ty: k::Term<TypeRef>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindNestedNamedRecord;
    #[k::requires(kequal::eq(StructuralType(actual), StructuralType(AggregateType::Record(fields))))]
    #[k::requires(IsOrdinaryRecordPattern(context))]
    fixed_nested_record: (crate::annotations::ResolvedAnnotation::Known(AggregateType::Record(fields)), _, pattern, written,
            Expected::Fixed(actual), field, slot, bindings, scope, context) =>
        FinishNestedProduct(BindRecordPattern(pattern,
            BoundFields::Ready(VariantFieldSlots(fields, 0, Child(slot, 1)), set::empty(), [], scope, context)),
            field, Expected::Fixed(actual), bindings, RecordPatternName::Written(written));
    #[k::requires(!kequal::eq(StructuralType(actual), StructuralType(AggregateType::Record(fields))))]
    wrong_nested_record_type: (crate::annotations::ResolvedAnnotation::Known(AggregateType::Record(fields)), _, _, _,
            Expected::Fixed(actual), _, _, _, _, _) =>
        BoundFields::Error("type-mismatch", BindingStep::End());
    missing_nested_record_namespace: (crate::annotations::ResolvedAnnotation::Rejected("unknown-namespace"), _, _, _,
            Expected::Fixed(AggregateType::Record(_)), _, _, _, _, _) =>
        BoundFields::Error("unknown-namespace", BindingStep::End());
    #[k::requires(!IsOrdinaryRecordPattern(context))]
    #[k::requires(kequal::eq(StructuralType(actual), StructuralType(AggregateType::Record(fields))))]
    projected_enum_record_field: (crate::annotations::ResolvedAnnotation::Known(AggregateType::Record(fields)), _, pattern, written,
            Expected::Fixed(actual), field, slot, bindings, scope, context) =>
        ProjectNestedRecordFields(BindRecordPattern(pattern,
            BoundFields::Ready(VariantFieldSlots(fields, 0, Child(slot, 1)), set::empty(), [], scope,
                PatternContext::RecordBinding(PatternMutable(context), PatternPublic(context)))),
            field, slot, Expected::Fixed(actual), written, bindings, context, BindingStep::End());
    #[k::requires(ChecksVariantSubjectBeforePayload(context))]
    inferred_projected_record_field: (crate::annotations::ResolvedAnnotation::Known(AggregateType::Record(fields)), name, pattern, written,
            actual @ Expected::Inferred(_), field, slot, bindings, scope @ Lexical::Scope(visible, _), context) =>
        ProjectNestedRecordFields(BindRecordPattern(pattern,
            BoundFields::Ready(VariantFieldSlots(fields, 0, Child(slot, 1)), set::empty(), [], scope,
                PatternContext::RecordBinding(PatternMutable(context), PatternPublic(context)))),
            field, slot, Expected::Fixed(AggregateType::Record(fields)), written, bindings, context,
            BindingStep::Check(actual, crate::record::RecordPatternReference(name, visible, AggregateType::Record(fields)),
                BindingStep::End()));
    #[k::requires(kequal::eq(SelectVariant(name, visible), Selected::Unsupported()))]
    missing_projected_record_constructor: (crate::annotations::ResolvedAnnotation::Rejected("unknown-parameter-type"),
            name, _, _, _, _, _, _, Lexical::Scope(visible, _), _) =>
        BoundFields::Error("unknown-record-constructor", BindingStep::End());
    #[k::equation(owise)]
    enum_record_payload: (_, name, pattern, _, ty, field, slot, bindings, scope @ Lexical::Scope(visible, _), context) =>
        BindNestedVariant(SelectVariant(name, visible), Nested::Record(pattern), ty, field, slot, bindings, scope, context);
}

#[k::function(partial)]
fn ProjectNestedRecordFields(
    bound: k::Term<VariantBindings>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    ty: k::Term<TypeRef>,
    written: k::Term<string::String>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    context: k::Term<ProductPatternContext>,
    prefix: k::Term<PatternSteps>,
) -> k::Term<VariantBindings>;

k::equations! {
    for ProjectNestedRecordFields;
    #[k::requires(map::size(pending) == 0)]
    project_complete_record_fields: (BoundFields::Ready(pending, _, children, scope, _), field, slot, ty, written, bindings, context, prefix) =>
        FinishProjectedRecord(crate::record::ProductFieldSteps(children, ty, BindingPlace::Local(slot),
            BindingState::Ready(scope, prefix), true),
            field, slot, ty, written, children, bindings, context);
    #[k::requires(map::size(pending) > 0)]
    project_missing_record_fields: (BoundFields::Ready(pending, _, children, _, _), _, _, _, _, _, _, prefix) =>
        BoundFields::Error("missing-record-field", FieldPatternChecks(children, prefix));
    project_record_fields_failed: (BoundFields::Error(reason, checks), _, _, _, _, _, _, prefix) =>
        BoundFields::Error(reason, AppendPayloadSteps(checks, prefix));
    project_record_fields_unsupported: (BoundFields::Unsupported(), _, _, _, _, _, _, _) => BoundFields::Unsupported();
}

#[k::function(partial)]
fn FinishProjectedRecord(
    state: k::Term<PatternState>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    ty: k::Term<TypeRef>,
    written: k::Term<string::String>,
    children: k::Term<List<PlannedVariantBinding>>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for FinishProjectedRecord;
    resolved_projected_record: (BindingState::Ready(scope, steps), field, slot, ty, written, children, bindings, context) =>
        BoundFields::Positional(list::concat(bindings, list::item(FieldSlot::ProjectedRecord(
            field, slot, ty, written, children, steps))), scope, context);
    invalid_projected_record: (BindingState::Error(reason), _, _, _, _, _, _, _) => BoundFields::Error(reason, BindingStep::End());
    invalid_projected_record_prefix: (BindingState::ErrorAfterChecks(reason, checks), _, _, _, _, _, _, _) =>
        BoundFields::Error(reason, ProjectedPatternChecks(checks, BindingStep::End()));
    unsupported_projected_record: (BindingState::Unsupported(), _, _, _, _, _, _, _) => BoundFields::Unsupported();
}

k::sorts! { NestedRecordPatternName; }

#[k::constructors(sort = NestedRecordPatternName, result = k::KResult, internal)]
pub enum RecordPatternName {
    #[k::syntax("#anonymousNestedProduct")]
    Anonymous(),
    #[k::syntax("#writtenNestedRecord({name})")]
    Written { name: string::String },
}

#[k::function(partial)]
fn NestedProductBinding(
    name: k::Term<NestedRecordPatternName>,
    field: k::Term<Int>,
    ty: k::Term<TypeRef>,
    children: k::Term<List<PlannedVariantBinding>>,
) -> k::Term<PlannedVariantBinding>;

k::equations! {
    for NestedProductBinding;
    anonymous_product_binding: (RecordPatternName::Anonymous(), field, ty, children) =>
        FieldSlot::Product(field, ty, children);
    written_record_binding: (RecordPatternName::Written(written), field, ty, children) =>
        FieldSlot::RecordProduct(field, ty, written, children);
}

#[k::function(partial)]
fn FinishNestedProduct(
    state: k::Term<VariantBindings>,
    field: k::Term<Int>,
    ty: k::Term<TypeRef>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    name: k::Term<NestedRecordPatternName>,
) -> k::Term<VariantBindings>;

k::equations! {
    for FinishNestedProduct;
    #[k::requires(map::size(pending) == 0)]
    resolved_record_fields: (BoundFields::Ready(pending, _, children, scope, context), field, ty, bindings, name) =>
        FinishNestedProduct(BoundFields::Positional(children, scope, context), field, ty, bindings, name);
    resolved_product_fields: (BoundFields::Positional(children, scope, context), field, ty, bindings, name) =>
        BoundFields::Positional(list::concat(bindings, list::item(NestedProductBinding(name, field, ty, children))), scope, context);
    #[k::requires(map::size(pending) > 0)]
    remaining_record_fields: (BoundFields::Ready(pending, _, children, _, _), _, _, _, _) =>
        BoundFields::Error("missing-record-field", FieldPatternChecks(children, BindingStep::End()));
    invalid_record_fields: (error @ BoundFields::Error(_, _), _, _, _, _) => error;
    unmodeled_record_fields: (BoundFields::Unsupported(), _, _, _, _) => BoundFields::Unsupported();
}

#[k::function(partial)]
fn BindNestedVariant(
    selected: k::Term<VariantSelection>,
    pattern: k::Term<NestedPattern>,
    ty: k::Term<TypeRef>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindNestedVariant;
    resolve_nested_constructor: (selected @ Selected::Known(_, payload, _), pattern, ty, field, slot, bindings, scope, context) =>
        BindKnownNestedVariant(CheckNestedConstructor(pattern, PayloadForm(payload)), selected,
            pattern, ty, field, slot, bindings, scope, context);
    #[k::requires(AllowsClosedNestedPrelude(context))]
    closed_nested_option_none: (Selected::OptionNone(), pattern, Expected::Fixed(ty), field, slot, bindings, scope, context) =>
        BindClosedPreludePattern(Prelude::Option(), "None", ConstructorForm::Unit(), pattern, ty, field, slot, bindings, scope, context);
    #[k::requires(AllowsClosedNestedPrelude(context))]
    closed_nested_option_some: (Selected::OptionSome(), pattern, Expected::Fixed(ty), field, slot, bindings, scope, context) =>
        BindClosedPreludePattern(Prelude::Option(), "Some", ConstructorForm::Positional(1), pattern, ty, field, slot, bindings, scope, context);
    #[k::requires(AllowsClosedNestedPrelude(context))]
    closed_nested_result_ok: (Selected::ResultCase(0), pattern, Expected::Fixed(ty), field, slot, bindings, scope, context) =>
        BindClosedPreludePattern(Prelude::Result(), "Ok", ConstructorForm::Positional(1), pattern, ty, field, slot, bindings, scope, context);
    #[k::requires(AllowsClosedNestedPrelude(context))]
    closed_nested_result_err: (Selected::ResultCase(1), pattern, Expected::Fixed(ty), field, slot, bindings, scope, context) =>
        BindClosedPreludePattern(Prelude::Result(), "Err", ConstructorForm::Positional(1), pattern, ty, field, slot, bindings, scope, context);
    #[k::requires(InferNestedPrelude(ty))]
    #[k::requires(ChecksVariantSubjectBeforePayload(context))]
    infer_nested_option_none: (Selected::OptionNone(), pattern, ty, field, slot, bindings, scope, context) =>
        PlanNestedPrelude(Prelude::Option(), 0, ConstructorForm::Unit(), pattern, ty, field, slot, bindings, scope, context);
    #[k::requires(InferNestedPrelude(ty))]
    #[k::requires(ChecksVariantSubjectBeforePayload(context))]
    infer_nested_option_some: (Selected::OptionSome(), pattern, ty, field, slot, bindings, scope, context) =>
        PlanNestedPrelude(Prelude::Option(), 1, ConstructorForm::Positional(1), pattern, ty, field, slot, bindings, scope, context);
    #[k::requires(InferNestedPrelude(ty))]
    #[k::requires(ChecksVariantSubjectBeforePayload(context))]
    infer_nested_result: (Selected::ResultCase(tag), pattern, ty, field, slot, bindings, scope, context) =>
        PlanNestedPrelude(Prelude::Result(), tag, ConstructorForm::Positional(1), pattern, ty, field, slot, bindings, scope, context);
    unknown_nested_namespace: (Selected::MissingNamespace(_), _, _, _, _, _, _, _) => BoundFields::Error("unknown-namespace", BindingStep::End());
    unknown_nested_constructor: (Selected::Unknown(), pattern, _, _, _, _, _, _) =>
        BoundFields::Error(VariantConstructorLookupProblem(pattern), BindingStep::End());
    #[k::equation(owise)]
    unsupported_nested_enum: (_, _, _, _, _, _, _, _) => BoundFields::Unsupported();
}

#[k::function(total)]
fn InferNestedPrelude(subject: k::Term<TypeRef>) -> k::Term<Bool>;

k::equations! {
    for InferNestedPrelude;
    inferred_nested_prelude: (Expected::Inferred(_)) => true;
    source_nested_prelude: (Expected::PreludeEnum(_, _)) => true;
    #[k::equation(owise)]
    other_nested_prelude: (_) => false;
}

#[k::function(partial)]
fn PlanNestedPrelude(
    scheme: k::Term<PreludeEnum>,
    tag: k::Term<Int>,
    form: k::Term<VariantConstructorForm>,
    pattern: k::Term<NestedPattern>,
    actual: k::Term<TypeRef>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings> {
    let first = Expected::Inferred(Child(slot, 3));
    let second = Expected::Inferred(Child(slot, 4));
    let expected = Expected::PreludeEnum(scheme, PreludeArmArguments(scheme, first, second));
    BindInferredNestedPrelude(
        CheckNestedConstructor(pattern, form),
        pattern,
        actual,
        expected,
        PreludeArmPayload(scheme, tag, expected, first),
        field,
        tag,
        slot,
        bindings,
        scope,
        context,
    )
}

#[k::function(partial)]
fn BindInferredNestedPrelude(
    admitted: k::Term<NestedConstructorAdmission>,
    pattern: k::Term<NestedPattern>,
    actual: k::Term<TypeRef>,
    expected: k::Term<TypeRef>,
    payload: k::Term<TypeRef>,
    field: k::Term<Int>,
    tag: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindInferredNestedPrelude;
    reject_inferred_nested_constructor: (NestedConstructor::Rejected(reason), _, _, _, _, _, _, _, _, _, _) =>
        BoundFields::Error(reason, BindingStep::End());
    infer_nested_unit: (NestedConstructor::Admitted(), pattern @ Nested::Unit(), actual, expected, _, field, tag, _, bindings, scope, context) =>
        FinishNestedFields(BoundFields::Positional([], scope, context),
            field, expected, tag, 2, bindings, context,
            BindingStep::CheckVariant(actual, expected, NestedSubjectMismatch(pattern), BindingStep::End()));
    infer_nested_payload: (NestedConstructor::Admitted(), pattern @ Nested::Tuple(fields), actual, expected, payload, field, tag, slot, bindings, scope, context) =>
        FinishNestedFields(BindTupleVariantFields(fields, RefMembers::More(payload, RefMembers::End()), 0, Child(slot, 1),
            BoundFields::Positional([], scope, NestedVariantPayloadContext(context))),
            field, expected, tag, 2, bindings, context,
            BindingStep::CheckVariant(actual, expected, NestedSubjectMismatch(pattern), BindingStep::End()));
}

k::sorts! { NestedConstructorAdmission; VariantConstructorForm; }

#[k::constructors(sort = VariantConstructorForm, result = k::KResult)]
enum ConstructorForm {
    #[k::syntax("#unitVariantForm")]
    Unit(),
    #[k::syntax("#positionalVariantForm({arity})")]
    Positional { arity: Int },
    #[k::syntax("#namedVariantForm")]
    Named(),
}

#[k::function(partial)]
fn PayloadForm(payload: k::Term<VariantPayload>) -> k::Term<VariantConstructorForm>;

k::equations! {
    for PayloadForm;
    unit_payload_form: (Payload::Unit()) => ConstructorForm::Unit();
    positional_payload_form: (Payload::Tuple(members)) => ConstructorForm::Positional(list::size(VariantParameterTypes(members)));
    named_payload_form: (Payload::Record(_)) => ConstructorForm::Named();
}

#[k::function(total)]
fn AllowsClosedNestedPrelude(context: k::Term<ProductPatternContext>) -> k::Term<Bool>;

k::equations! {
    for AllowsClosedNestedPrelude;
    prelude_match_context: (PatternContext::Match()) => true;
    prelude_variant_fallback_context: (PatternContext::VariantLetElse(_, _)) => true;
    #[k::equation(owise)]
    prelude_record_context: (context) => IsOrdinaryRecordPattern(context);
}

#[k::function(partial)]
fn BindClosedPreludePattern(
    scheme: k::Term<PreludeEnum>,
    name: k::Term<string::String>,
    form: k::Term<VariantConstructorForm>,
    pattern: k::Term<NestedPattern>,
    ty: k::Term<ValueType>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings> {
    BindKnownNestedVariant(
        CheckNestedConstructor(pattern, form),
        ClosedPreludeVariant(scheme, name, PreludeShape(ty), ty),
        pattern,
        Expected::Fixed(ty),
        field,
        slot,
        bindings,
        scope,
        context,
    )
}

#[k::function(partial)]
fn ClosedPreludeVariant(
    scheme: k::Term<PreludeEnum>,
    name: k::Term<string::String>,
    shape: k::Term<TypeRef>,
    ty: k::Term<ValueType>,
) -> k::Term<VariantSelection>;

k::equations! {
    for ClosedPreludeVariant;
    matching_prelude_shape: (scheme, name, Expected::PreludeEnum(scheme, _), ty @ AggregateType::Enum(_, variants)) =>
        FindVariant(variants, 0, name, Expected::Fixed(ty));
    #[k::equation(owise)]
    incompatible_prelude_shape: (_, _, _, _) => Selected::Unknown();
}

#[k::constructors(sort = NestedConstructorAdmission, result = k::KResult)]
enum NestedConstructor {
    #[k::syntax("#admitNestedConstructor")]
    Admitted(),
    #[k::syntax("#rejectNestedConstructor({reason})")]
    Rejected { reason: string::String },
}

#[k::function(partial)]
fn CheckNestedConstructor(
    pattern: k::Term<NestedPattern>,
    form: k::Term<VariantConstructorForm>,
) -> k::Term<NestedConstructorAdmission>;

k::equations! {
    for CheckNestedConstructor;
    named_constructor: (Nested::Record(_), ConstructorForm::Named()) => NestedConstructor::Admitted();
    #[k::requires(list::size(fields) == arity)]
    positional_constructor: (Nested::Tuple(fields), ConstructorForm::Positional(arity)) => NestedConstructor::Admitted();
    #[k::requires(list::size(fields) != arity)]
    positional_constructor_arity: (Nested::Tuple(fields), ConstructorForm::Positional(arity)) =>
        NestedConstructor::Rejected("enum-payload-mismatch");
    unit_constant: (Nested::Unit(), ConstructorForm::Unit()) => NestedConstructor::Admitted();
    #[k::equation(owise)]
    wrong_constructor_form: (pattern, form) => NestedConstructor::Rejected(WrongVariantConstructorForm(pattern, form));
}

#[k::function(total)]
fn WrongVariantConstructorForm(
    pattern: k::Term<NestedPattern>,
    form: k::Term<VariantConstructorForm>,
) -> k::Term<string::String>;

k::equations! {
    for WrongVariantConstructorForm;
    // A bare positional name resolves to its constructor function, not an enum value.
    positional_function_constant: (Nested::Unit(), ConstructorForm::Positional(_)) => "enum-scrutinee-mismatch";
    #[k::equation(owise)]
    wrong_form_lookup: (pattern, _) => VariantConstructorLookupProblem(pattern);
}

#[k::function(total)]
fn VariantConstructorLookupProblem(pattern: k::Term<NestedPattern>) -> k::Term<string::String>;

k::equations! {
    for VariantConstructorLookupProblem;
    named_constructor_not_found: (Nested::Record(_)) => "unknown-record-constructor";
    #[k::equation(owise)]
    constant_not_found: (_) => "unbound-name";
}

#[k::function(partial)]
fn BindKnownNestedVariant(
    admission: k::Term<NestedConstructorAdmission>,
    selected: k::Term<VariantSelection>,
    pattern: k::Term<NestedPattern>,
    ty: k::Term<TypeRef>,
    field: k::Term<Int>,
    slot: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindKnownNestedVariant;
    bad_nested_constructor: (NestedConstructor::Rejected(reason), _, _, _, _, _, _, _, _) =>
        BoundFields::Error(reason, BindingStep::End());
    wrong_prelude_subject: (NestedConstructor::Admitted(), Selected::Unknown(), pattern, _, _, _, _, _, _) =>
        BoundFields::Error(NestedSubjectMismatch(pattern), BindingStep::End());
    #[k::requires(kequal::eq(StructuralType(VariantLayout(actual)), StructuralType(expected)))]
    match_nested_enum: (NestedConstructor::Admitted(), Selected::Known(tag, payload, actual), pattern,
            Expected::Fixed(expected @ AggregateType::Enum(_, variants)), field, slot, bindings, scope, context) =>
        FinishNestedFields(BindNestedFields(pattern, payload, slot, scope, NestedVariantPayloadContext(context)),
            field, Expected::Fixed(expected), tag, list::size(variants), bindings, context, BindingStep::End());
    #[k::requires(ChecksVariantSubjectBeforePayload(context))]
    infer_nested_enum_match: (NestedConstructor::Admitted(), Selected::Known(tag, payload, declared @ Expected::DeclaredEnum(_, layout, variants)),
            pattern, subject @ Expected::Inferred(_), field, slot, bindings, scope, context) =>
        FinishNestedFields(BindNestedFields(pattern, payload, slot, scope, NestedVariantPayloadContext(context)),
            field, Expected::Fixed(layout), tag, list::size(variants), bindings, context,
            BindingStep::CheckVariant(subject, declared, NestedSubjectMismatch(pattern), BindingStep::End()));
    #[k::requires(!kequal::eq(StructuralType(VariantLayout(actual)), StructuralType(expected)))]
    wrong_nested_enum: (NestedConstructor::Admitted(), Selected::Known(_, _, actual), pattern, Expected::Fixed(expected), _, _, _, _, _) =>
        BoundFields::Error(NestedSubjectMismatch(pattern), BindingStep::End());
    #[k::equation(owise)]
    unsupported_nested_subject: (_, _, _, _, _, _, _, _, _) => BoundFields::Unsupported();
}

#[k::function(total)]
fn NestedSubjectMismatch(pattern: k::Term<NestedPattern>) -> k::Term<string::String>;

k::equations! {
    for NestedSubjectMismatch;
    named_payload_subject: (Nested::Record(_)) => "type-mismatch";
    #[k::equation(owise)]
    positional_payload_subject: (_) => "enum-scrutinee-mismatch";
}

#[k::function(total)]
fn NestedVariantPayloadContext(
    context: k::Term<ProductPatternContext>,
) -> k::Term<ProductPatternContext>;

k::equations! {
    for NestedVariantPayloadContext;
    // A product under a variant projects from its captured payload slot.
    binding_payload_context: (PatternContext::RecordBinding(mutable, public)) => PatternContext::VariantLetElse(mutable, public);
    fallback_payload_context: (PatternContext::LetElse(mutable, public)) => PatternContext::VariantLetElse(mutable, public);
    #[k::equation(owise)]
    existing_payload_context: (context) => context;
}

#[k::function(partial)]
fn BindNestedFields(
    pattern: k::Term<NestedPattern>,
    payload: k::Term<VariantPayload>,
    slot: k::Term<Int>,
    scope: k::Term<crate::plan::Scope>,
    context: k::Term<ProductPatternContext>,
) -> k::Term<VariantBindings>;

k::equations! {
    for BindNestedFields;
    nested_unit_fields: (Nested::Unit(), Payload::Unit(), _, scope, context) => BoundFields::Positional([], scope, context);
    nested_tuple_fields: (Nested::Tuple(fields), Payload::Tuple(members), slot, scope, context) =>
        BindTupleVariantFields(fields, Shape(members), 0, Child(slot, 1), BoundFields::Positional([], scope, context));
    nested_record_fields: (Nested::Record(fields), Payload::Record(members), slot, scope, context) =>
        BindRecordPattern(fields, BoundFields::Ready(VariantFieldSlots(members, 0, Child(slot, 1)), set::empty(), [], scope, context));
}

#[k::function(partial)]
fn FinishNestedFields(
    state: k::Term<VariantBindings>,
    field: k::Term<Int>,
    ty: k::Term<TypeRef>,
    tag: k::Term<Int>,
    count: k::Term<Int>,
    bindings: k::Term<List<PlannedVariantBinding>>,
    context: k::Term<ProductPatternContext>,
    checks: k::Term<PatternSteps>,
) -> k::Term<VariantBindings>;

k::equations! {
    for FinishNestedFields;
    bound_nested_fields: (BoundFields::Positional(children, scope, _), field, ty, tag, count, bindings, context, checks) =>
        BoundFields::Positional(list::concat(bindings, list::item(FieldSlot::Nested(field, ty, tag, count, children, checks))), scope, context);
    #[k::requires(map::size(pending) == 0)]
    nested_named_fields: (BoundFields::Ready(pending, _, children, scope, inner), field, ty, tag, count, bindings, context, checks) =>
        FinishNestedFields(BoundFields::Positional(children, scope, inner), field, ty, tag, count, bindings, context, checks);
    #[k::requires(map::size(pending) > 0)]
    remaining_nested_fields: (BoundFields::Ready(pending, _, children, _, _), _, _, _, _, _, _, checks) =>
        BoundFields::Error("missing-record-field", FieldPatternChecks(children, checks));
    nested_field_error: (BoundFields::Error(reason, child_checks), _, _, _, _, _, _, checks) =>
        BoundFields::Error(reason, AppendPayloadSteps(child_checks, checks));
    no_nested_fields: (BoundFields::Unsupported(), _, _, _, _, _, _, _) => BoundFields::Unsupported();
}
