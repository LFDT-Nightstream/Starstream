//! Check tuples and irrefutable structural bindings.

use crate::annotations::{AnnotationResolution, ResolvedAnnotation};
use crate::names::IdentifierText;
use crate::plan::{
    BindingPlace, BodyDestination, BoundName, Child, Collect, Lexical, LocalPlace, Pending, Place,
    Plan, PlanBody, PlanCoercibleValue, PlanValue, RequirePublic, Scope, ValueScope, ValueScopeFor,
};
use crate::types::{Equate, Expected, RefMembers, Solution, TypeRef, TypeRefs};
use crate::variants::{PlannedVariantBinding, VariantPayloadSteps};
use k::builtin::{Bool, Int, List, map, set, string};
use starstream_syntax::{
    BindingElements, BindingItems, BindingPattern, Body, BracedBlock, RadixInteger, SourceExpr,
    SourceIdentifier, TupleBinding, TupleBindingMode, TupleBindingModifier, TupleElements,
    TupleExpr, TupleItems, TupleModifier, TuplePattern, TuplePatternSyntax, TupleSyntax, UnitExpr,
};
use starstream_typed_ast::value_type::AggregateType;

k::sorts! { ProductPlan; PatternState; PatternSteps; ProductPatternContext; ProductTests; }

#[k::constructors(sort = ProductPlan, result = k::KResult, internal)]
pub enum PlannedMembers {
    #[k::syntax("#productMember({ty}, {value}, {rest})")]
    Member {
        ty: TypeRef,
        value: Plan,
        rest: ProductPlan,
    },
    #[k::syntax("#endProduct")]
    End(),
}

#[k::function(partial, internal)]
pub fn PlanProduct(
    tuple: k::Term<TupleExpr>,
    ty: k::Term<TypeRef>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanElements(
    elements: k::Term<TupleElements>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<ProductPlan>;

#[k::function(partial, internal)]
pub fn PlanMember(
    value: k::Term<SourceExpr>,
    rest: k::Term<ProductPlan>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<ProductPlan> {
    PlannedMembers::Member(
        Expected::Inferred(id),
        PlanValue(value, Expected::Inferred(id), scope, Child(id, 1)),
        rest,
    )
}

k::equations! {
    for PlanProduct;
    tuple_constructor: (TupleSyntax::Tuple(first, rest), ty, scope, id) =>
        Pending::Tuple(PlanMember(first, PlanElements(rest, scope, Child(id, 2)), scope, Child(id, 1)), ty);
}

k::equations! {
    for PlanElements;
    more_expressions: (TupleItems::More(value, rest), scope, id) =>
        PlanMember(value, PlanElements(rest, scope, Child(id, 2)), scope, Child(id, 1));
    last_expression_with_comma: (TupleItems::Trailing(value), scope, id) =>
        PlanMember(value, PlannedMembers::End(), scope, Child(id, 1));
}

#[k::equation]
fn last_expression(
    value: SourceExpr,
    scope: ValueScope,
    id: Int,
    k::term![PlanElements(value, scope, id)]: k::Term<ProductPlan>,
) -> k::Term<ProductPlan> {
    PlanMember(value, PlannedMembers::End(), scope, Child(id, 1))
}

#[k::function(partial, internal)]
pub fn CollectProducts(
    members: k::Term<ProductPlan>,
    ty: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution> {
    Equate(
        ty,
        Expected::Product(ProductShape(members)),
        CollectEachMember(members, solution),
    )
}

#[k::function(partial, internal)]
pub fn ProductShape(members: k::Term<ProductPlan>) -> k::Term<TypeRefs>;

#[k::function(partial, internal)]
pub fn CollectEachMember(
    members: k::Term<ProductPlan>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for ProductShape;
    tuple_member_type: (PlannedMembers::Member(ty, _, rest)) => RefMembers::More(ty, ProductShape(rest));
    empty_product_signature: (PlannedMembers::End()) => RefMembers::End();
}

k::equations! {
    for CollectEachMember;
    constrain_member: (PlannedMembers::Member(_, value, rest), solution) =>
        CollectEachMember(rest, Collect(value, solution));
    end_member_constraints: (PlannedMembers::End(), solution) => solution;
}

#[k::constructors(sort = PatternState, result = k::KResult, internal)]
pub enum BindingState {
    #[k::syntax("#patternBound({scope}, {steps})")]
    Ready { scope: Scope, steps: PatternSteps },
    #[k::syntax("#patternError({reason})")]
    Error { reason: string::String },
    #[k::syntax("#patternErrorAfterChecks({reason}, {steps})")]
    ErrorAfterChecks {
        reason: string::String,
        steps: PatternSteps,
    },
    #[k::syntax("#unsupportedBindingPattern")]
    Unsupported(),
}

#[k::constructors(sort = PatternSteps, result = k::KResult, internal)]
pub enum BindingStep {
    #[k::syntax("#patternCopy({slot}, {place}, {ty}, {previous})")]
    Copy {
        slot: Int,
        place: Place,
        ty: TypeRef,
        previous: PatternSteps,
    },
    #[k::syntax("#patternLexicalSlot({slot}, {ty}, {previous})")]
    LexicalSlot {
        slot: Int,
        ty: TypeRef,
        previous: PatternSteps,
    },
    #[k::syntax("#patternConstraint({subject}, {pattern}, {previous})")]
    Check {
        subject: TypeRef,
        pattern: TypeRef,
        previous: PatternSteps,
    },
    #[k::syntax("#patternVariantConstraint({subject}, {pattern}, {reason}, {previous})")]
    CheckVariant {
        subject: TypeRef,
        pattern: TypeRef,
        reason: string::String,
        previous: PatternSteps,
    },
    #[k::syntax("#patternBooleanTest({place}, {ty}, {value}, {previous})")]
    TestBoolean {
        place: Place,
        ty: TypeRef,
        value: Bool,
        previous: PatternSteps,
    },
    #[k::syntax("#patternIntegerTest({place}, {ty}, {literal}, {previous})")]
    TestInteger {
        place: Place,
        ty: TypeRef,
        literal: Plan,
        previous: PatternSteps,
    },
    #[k::syntax("#patternVariantTest({place}, {ty}, {tag}, {count}, {fields}, {previous})")]
    TestVariant {
        place: Place,
        ty: TypeRef,
        tag: Int,
        count: Int,
        fields: List<PlannedVariantBinding>,
        previous: PatternSteps,
    },
    #[k::syntax("#patternLiteralConstraint({literal}, {previous})")]
    CheckLiteral {
        literal: Plan,
        previous: PatternSteps,
    },
    #[k::syntax("#noBindingSteps")]
    End(),
}

#[k::constructors(sort = ProductPatternContext, result = k::KResult, internal)]
pub enum PatternContext {
    #[k::syntax("#productLetPattern({mutable}, {public})")]
    Let { mutable: Bool, public: Bool },
    #[k::syntax("#productMatchPattern")]
    Match(),
    #[k::syntax("#ordinaryRecordBindingPattern({mutable}, {public})")]
    RecordBinding { mutable: Bool, public: Bool },
    #[k::syntax("#productLetElsePattern({mutable}, {public})")]
    LetElse { mutable: Bool, public: Bool },
    #[k::syntax("#variantLetElsePattern({mutable}, {public})")]
    VariantLetElse { mutable: Bool, public: Bool },
}

#[k::constructors(sort = ProductTests, result = k::KResult, internal)]
pub enum ProductTest {
    #[k::syntax("#testProductBoolean({place}, {ty}, {value}, {next})")]
    Boolean {
        place: Place,
        ty: TypeRef,
        value: Bool,
        next: ProductTests,
    },
    #[k::syntax("#testProductInteger({place}, {ty}, {literal}, {next})")]
    Integer {
        place: Place,
        ty: TypeRef,
        literal: Plan,
        next: ProductTests,
    },
    #[k::syntax("#testProductVariant({place}, {ty}, {tag}, {count}, {fields}, {next})")]
    Variant {
        place: Place,
        ty: TypeRef,
        tag: Int,
        count: Int,
        fields: List<PlannedVariantBinding>,
        next: ProductTests,
    },
    #[k::syntax("#noProductTests")]
    End(),
}

#[k::function(total, internal)]
pub fn PatternMutable(context: k::Term<ProductPatternContext>) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn ExtractProductTests(
    steps: k::Term<PatternSteps>,
    tests: k::Term<ProductTests>,
) -> k::Term<ProductTests>;

k::equations! {
    for PatternMutable;
    binding_mutability: (PatternContext::Let(mutable, _)) => mutable;
    readonly_match: (PatternContext::Match()) => false;
    ordinary_record_binding_mutability: (PatternContext::RecordBinding(mutable, _)) => mutable;
    let_else_mutability: (PatternContext::LetElse(mutable, _)) => mutable;
    variant_else_mutability: (PatternContext::VariantLetElse(mutable, _)) => mutable;
}

k::equations! {
    for ExtractProductTests;
    from_boolean_constraint: (BindingStep::TestBoolean(place, ty, value, previous), tests) =>
        ExtractProductTests(previous, ProductTest::Boolean(place, ty, value, tests));
    from_integer_constraint: (BindingStep::TestInteger(place, ty, literal, previous), tests) =>
        ExtractProductTests(previous, ProductTest::Integer(place, ty, literal, tests));
    from_variant_guard: (BindingStep::TestVariant(place, ty, tag, count, fields, previous), tests) =>
        ExtractProductTests(previous, ProductTest::Variant(place, ty, tag, count, fields, tests));
    skip_binding_copy: (BindingStep::Copy(_, _, _, previous), tests) => ExtractProductTests(previous, tests);
    skip_lexical_field_slot: (BindingStep::LexicalSlot(_, _, previous), tests) => ExtractProductTests(previous, tests);
    skip_shape_check: (BindingStep::Check(_, _, previous), tests) => ExtractProductTests(previous, tests);
    skip_variant_shape_check: (BindingStep::CheckVariant(_, _, _, previous), tests) => ExtractProductTests(previous, tests);
    skip_literal_check: (BindingStep::CheckLiteral(_, previous), tests) => ExtractProductTests(previous, tests);
    all_product_tests: (BindingStep::End(), tests) => tests;
}

#[k::function(total, internal)]
pub fn PatternPublic(context: k::Term<ProductPatternContext>) -> k::Term<Bool>;

k::equations! {
    for PatternPublic;
    binding_visibility: (PatternContext::Let(_, public)) => public;
    private_match: (PatternContext::Match()) => false;
    ordinary_record_binding_visibility: (PatternContext::RecordBinding(_, public)) => public;
    let_else_visibility: (PatternContext::LetElse(_, public)) => public;
    variant_else_visibility: (PatternContext::VariantLetElse(_, public)) => public;
}

#[k::function(partial, internal)]
pub fn PlanProductBinding(
    pattern: k::Term<TuplePattern>,
    ty: k::Term<TypeRef>,
    context: k::Term<ProductPatternContext>,
    value: k::Term<SourceExpr>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PrepareProductBinding(
    pattern: k::Term<TuplePattern>,
    ty: k::Term<TypeRef>,
    context: k::Term<ProductPatternContext>,
    scope: k::Term<Scope>,
    slot: k::Term<Int>,
    id: k::Term<Int>,
) -> k::Term<PatternState> {
    BindProduct(
        pattern,
        ty,
        BindingPlace::Local(slot),
        context,
        BindingState::Ready(scope, BindingStep::End()),
        id,
    )
}

#[k::function(partial, internal)]
pub fn PlanBoundBody(
    state: k::Term<PatternState>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn ApplyBindingSteps(steps: k::Term<PatternSteps>, body: k::Term<Plan>) -> k::Term<Plan>;

k::equations! {
    for PlanProductBinding;
    use Lexical::Scope;
    save_destructured_value: (pattern, ty, context, value, next, destination, Scope(visible, declared), id) =>
        Pending::Initialize(id, RequirePublic(PatternPublic(context),
            PlanValue(value, ty, ValueScopeFor(visible, destination), Child(id, 1))),
            PlanBoundBody(PrepareProductBinding(pattern, ty, context, Scope(visible, declared), id, Child(id, 2)),
                next, destination, Child(id, 3)));
}

#[k::function(total)]
fn TupleBindingContext(mode: k::Term<TupleBindingMode>) -> k::Term<ProductPatternContext>;

k::equations! {
    for TupleBindingContext;
    use TupleBinding::*;
    private_tuple_mode: (PrivateTupleBinding()) => PatternContext::Let(false, false);
    private_mutable_tuple_mode: (PrivateMutableTupleBinding()) => PatternContext::Let(true, false);
    public_tuple_mode: (PublicTupleBinding()) => PatternContext::Let(false, true);
    public_mutable_tuple_mode: (PublicMutableTupleBinding()) => PatternContext::Let(true, true);
}

#[k::function(total, internal)]
pub fn ModifiedTupleBindingMode(
    modifier: k::Term<TupleBindingModifier>,
) -> k::Term<TupleBindingMode>;

k::equations! {
    for ModifiedTupleBindingMode;
    mutable_mode: (TupleModifier::MutableTupleModifier()) => TupleBinding::PrivateMutableTupleBinding();
    public_mode: (TupleModifier::PublicTupleModifier()) => TupleBinding::PublicTupleBinding();
    public_mutable_mode: (TupleModifier::PublicMutableTupleModifier()) => TupleBinding::PublicMutableTupleBinding();
}

#[k::function(total, internal)]
pub fn TupleLetElseContext(mode: k::Term<TupleBindingMode>) -> k::Term<ProductPatternContext> {
    let context = TupleBindingContext(mode);
    PatternContext::LetElse(PatternMutable(context), PatternPublic(context))
}

#[k::function(partial, internal)]
pub fn PlanAnnotatedProductLetElse(
    mode: k::Term<TupleBindingMode>,
    pattern: k::Term<starstream_syntax::pattern::DestructuringPattern>,
    annotation: k::Term<AnnotationResolution>,
    value: k::Term<SourceExpr>,
    fallback: k::Term<BracedBlock>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanAnnotatedProductLetElse;
    known_product_else_type: (mode, pattern, ResolvedAnnotation::Known(ty), value, fallback, next,
            destination, scope @ Lexical::Scope(visible, _), id) =>
        crate::control::PlanDestructuringLetElse(pattern, Expected::Fixed(ty), TupleLetElseContext(mode),
            PlanAnnotatedElseInitializer(pattern, Expected::Fixed(ty), value, ValueScopeFor(visible, destination), Child(id, 1)),
            fallback, next, destination, scope, id);
    invalid_product_else_type: (_, _, ResolvedAnnotation::Rejected(reason), _, _, _, _, _, _) => Pending::Error(reason);
}

#[k::function(partial)]
fn PlanAnnotatedElseInitializer(
    pattern: k::Term<starstream_syntax::pattern::DestructuringPattern>,
    ty: k::Term<TypeRef>,
    value: k::Term<SourceExpr>,
    scope: k::Term<ValueScope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::equation]
fn annotated_tuple_initializer(
    pattern: TuplePattern,
    ty: TypeRef,
    value: SourceExpr,
    scope: ValueScope,
    id: Int,
    k::term![PlanAnnotatedElseInitializer(pattern, ty, value, scope, id)]: k::Term<Plan>,
) -> k::Term<Plan> {
    PlanValue(value, ty, scope, id)
}

k::equations! {
    for PlanAnnotatedElseInitializer;
    #[k::equation(owise)]
    annotated_named_initializer: (_, ty, value, scope, id) =>
        Pending::AnnotatedInitializer(PlanCoercibleValue(value, ty, scope, id));
}

#[k::function(partial, internal)]
pub fn PlanAnnotatedStructuredBinding(
    mode: k::Term<TupleBindingMode>,
    pattern: k::Term<starstream_syntax::pattern::DestructuringPattern>,
    annotation: k::Term<AnnotationResolution>,
    written: k::Term<starstream_syntax::TypeAnnotation>,
    value: k::Term<SourceExpr>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

k::equations! {
    for PlanAnnotatedStructuredBinding;
    annotated_enum_pattern: (mode, pattern, ResolvedAnnotation::DeclaredEnum(reference, _), _, value, next, destination, scope, id) =>
        crate::control::PlanAnnotatedPattern(pattern, reference, TupleBindingContext(mode), value, next, destination, scope, id);
    annotated_named_record_pattern: (mode, pattern, ResolvedAnnotation::NamedRecord(name, fields, _), _, value, next, destination, scope, id) =>
        crate::control::PlanAnnotatedPattern(pattern, Expected::NamedRecord(name, fields),
            TupleBindingContext(mode), value, next, destination, scope, id);
    annotated_pattern: (mode, pattern, ResolvedAnnotation::Known(ty), written, value, next, destination,
            scope @ Lexical::Scope(visible, _), id) =>
        crate::control::PlanAnnotatedPattern(pattern, crate::annotations::ScopedKnownTypeReference(written, ty, visible),
            TupleBindingContext(mode), value, next, destination, scope, id);
    invalid_product_type: (_, _, ResolvedAnnotation::Rejected(reason), _, _, _, _, _, _) => Pending::Error(reason);
}

k::equations! {
    for PlanBoundBody;
    plan_pattern_continuation: (BindingState::Ready(scope, steps), next, destination, id) =>
        ApplyBindingSteps(steps, PlanBody(next, destination, scope, id));
    failed_pattern_binding: (BindingState::Error(reason), _, _, _) => Pending::Error(reason);
    failed_pattern_after_checks: (BindingState::ErrorAfterChecks(reason, steps), _, _, _) =>
        ApplyBindingSteps(steps, Pending::Error(reason));
    unsupported_pattern_binding: (BindingState::Unsupported(), _, _, _) => Pending::Unsupported();
}

k::equations! {
    for ApplyBindingSteps;
    project_binding: (BindingStep::Copy(slot, place, ty, previous), body) =>
        ApplyBindingSteps(previous, Pending::Initialize(slot, Pending::Reference(place, ty, ty),
            Pending::LexicalScope(slot, ty, body)));
    bind_existing_variant_slot: (BindingStep::LexicalSlot(slot, ty, previous), body) =>
        ApplyBindingSteps(previous, Pending::LexicalScope(slot, ty, body));
    validate_binding: (BindingStep::Check(actual, expected, previous), body) =>
        ApplyBindingSteps(previous, Pending::CheckBindingType(actual, expected, body));
    validate_variant_binding: (BindingStep::CheckVariant(actual, expected, reason, previous), body) =>
        ApplyBindingSteps(previous, Pending::CheckVariantPatternType(actual, expected, reason, body));
    type_boolean_test: (BindingStep::TestBoolean(_, ty, _, previous), body) =>
        ApplyBindingSteps(previous, Pending::CheckBindingType(ty, Expected::Fixed(starstream_syntax::Type::Bool()), body));
    type_integer_test: (BindingStep::TestInteger(_, _, literal, previous), body) =>
        ApplyBindingSteps(previous, Pending::CheckBindingLiteral(literal, body));
    prepare_variant_payload: (BindingStep::TestVariant(_, _, _, _, fields, previous), body) =>
        ApplyBindingSteps(previous, ApplyBindingSteps(VariantPayloadSteps(fields, BindingStep::End()), body));
    type_literal_constraint: (BindingStep::CheckLiteral(literal, previous), body) =>
        ApplyBindingSteps(previous, Pending::CheckBindingLiteral(literal, body));
    all_bindings_ready: (BindingStep::End(), body) => body;
}

#[k::function(partial, internal)]
pub fn BindProduct(
    pattern: k::Term<TuplePattern>,
    ty: k::Term<TypeRef>,
    place: k::Term<Place>,
    context: k::Term<ProductPatternContext>,
    state: k::Term<PatternState>,
    id: k::Term<Int>,
) -> k::Term<PatternState>;

#[k::function(partial, internal)]
pub fn BindingTypes(elements: k::Term<BindingElements>, id: k::Term<Int>) -> k::Term<TypeRefs>;

#[k::function(partial, internal)]
pub fn BindChildren(
    elements: k::Term<BindingElements>,
    place: k::Term<Place>,
    parent_type: k::Term<TypeRef>,
    index: k::Term<Int>,
    context: k::Term<ProductPatternContext>,
    state: k::Term<PatternState>,
    id: k::Term<Int>,
) -> k::Term<PatternState>;

#[k::function(partial, internal)]
pub fn BindChild(
    pattern: k::Term<BindingPattern>,
    place: k::Term<Place>,
    context: k::Term<ProductPatternContext>,
    state: k::Term<PatternState>,
    id: k::Term<Int>,
) -> k::Term<PatternState>;

#[k::function(total, internal)]
pub fn PatternConstraint(
    state: k::Term<PatternState>,
    subject: k::Term<TypeRef>,
    pattern: k::Term<TypeRef>,
) -> k::Term<PatternState>;

k::equations! {
    for BindProduct;
    destructure_product: (TuplePatternSyntax::Tuple(first, rest), ty, place, context, state, id) =>
        BindChildren(rest, place, ty, 1, context,
            BindChild(first, BindingPlace::Element(place, ty, 0), context,
                PatternConstraint(state, ty, Expected::Product(RefMembers::More(
                    Expected::Inferred(Child(id, 1)), BindingTypes(rest, Child(id, 2))))), Child(id, 1)),
            Child(id, 2));
}

k::equations! {
    for BindingTypes;
    next_pattern_type: (BindingItems::More(_, rest), id) =>
        RefMembers::More(Expected::Inferred(Child(id, 1)), BindingTypes(rest, Child(id, 2)));
    trailing_pattern_type: (BindingItems::Trailing(_), id) =>
        RefMembers::More(Expected::Inferred(Child(id, 1)), RefMembers::End());
}

#[k::equation]
fn last_pattern_type(
    pattern: BindingPattern,
    id: Int,
    k::term![BindingTypes(pattern, id)]: k::Term<TypeRefs>,
) -> k::Term<TypeRefs> {
    RefMembers::More(Expected::Inferred(Child(id, 1)), RefMembers::End())
}

k::equations! {
    for BindChildren;
    bind_next_member: (BindingItems::More(member, rest), place, ty, index, context, state, id) =>
        BindChildren(rest, place, ty, index + 1, context,
            BindChild(member, BindingPlace::Element(place, ty, index), context, state, Child(id, 1)), Child(id, 2));
    bind_trailing_member: (BindingItems::Trailing(member), place, ty, index, context, state, id) =>
        BindChild(member, BindingPlace::Element(place, ty, index), context, state, Child(id, 1));
}

#[k::equation]
fn bind_last_member(
    member: BindingPattern,
    place: Place,
    ty: TypeRef,
    index: Int,
    context: ProductPatternContext,
    state: PatternState,
    id: Int,
    k::term![BindChildren(member, place, ty, index, context, state, id)]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    BindChild(
        member,
        BindingPlace::Element(place, ty, index),
        context,
        state,
        Child(id, 1),
    )
}

#[k::equation]
fn bind_nested_tuple(
    pattern: TuplePattern,
    place: Place,
    context: ProductPatternContext,
    state: PatternState,
    id: Int,
    k::term![BindChild(pattern, place, context, state, id)]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    BindProduct(pattern, Expected::Inferred(id), place, context, state, id)
}

#[k::equation]
fn bind_unit_pattern(
    unit: UnitExpr,
    state: PatternState,
    id: Int,
    k::term![BindChild(unit, _, _, state, id)]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    PatternConstraint(
        state,
        Expected::Inferred(id),
        Expected::Fixed(AggregateType::Unit()),
    )
}

#[k::equation]
fn test_boolean_pattern(
    value: Bool,
    place: Place,
    scope: Scope,
    previous: PatternSteps,
    id: Int,
    k::term![BindChild(
        value,
        place,
        PatternContext::Match(),
        BindingState::Ready(scope, previous),
        id
    )]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    BindingState::Ready(
        scope,
        BindingStep::TestBoolean(place, Expected::Inferred(id), value, previous),
    )
}

#[k::equation]
fn test_boolean_let_else_pattern(
    value: Bool,
    place: Place,
    scope: Scope,
    previous: PatternSteps,
    id: Int,
    k::term![BindChild(
        value,
        place,
        PatternContext::LetElse(_, _),
        BindingState::Ready(scope, previous),
        id
    )]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    BindingState::Ready(
        scope,
        BindingStep::TestBoolean(place, Expected::Inferred(id), value, previous),
    )
}

#[k::equation]
fn test_integer_let_else_pattern(
    value: Int,
    place: Place,
    scope: Scope,
    previous: PatternSteps,
    id: Int,
    k::term![BindChild(
        value,
        place,
        PatternContext::LetElse(_, _),
        BindingState::Ready(scope, previous),
        id
    )]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    let ty = Expected::Inferred(id);
    BindingState::Ready(
        scope,
        BindingStep::TestInteger(place, ty, Pending::Number(value, ty), previous),
    )
}

#[k::equation]
fn test_radix_let_else_pattern(
    value: RadixInteger,
    place: Place,
    scope: Scope,
    previous: PatternSteps,
    id: Int,
    k::term![BindChild(
        value,
        place,
        PatternContext::LetElse(_, _),
        BindingState::Ready(scope, previous),
        id
    )]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    let ty = Expected::Inferred(id);
    BindingState::Ready(
        scope,
        BindingStep::TestInteger(
            place,
            ty,
            crate::control::PlanPatternLiteral(value, ty),
            previous,
        ),
    )
}

#[k::equation]
fn reject_boolean_in_irrefutable_tuple(
    value: Bool,
    k::term![BindChild(
        value,
        _,
        PatternContext::Let(_, _),
        BindingState::Ready(_, _),
        _
    )]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    BindingState::Error("refutable-let-pattern")
}

#[k::equation]
fn reject_integer_in_irrefutable_tuple(
    value: Int,
    k::term![BindChild(
        value,
        _,
        PatternContext::Let(_, _),
        BindingState::Ready(_, _),
        _
    )]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    BindingState::Error("refutable-let-pattern")
}

#[k::equation]
fn reject_radix_integer_in_irrefutable_tuple(
    value: RadixInteger,
    k::term![BindChild(
        value,
        _,
        PatternContext::Let(_, _),
        BindingState::Ready(_, _),
        _
    )]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    BindingState::Error("refutable-let-pattern")
}

k::equations! {
    for PatternConstraint;
    keep_pattern_error: (BindingState::Error(reason), _, _) => BindingState::Error(reason);
    keep_pattern_error_after_checks: (error @ BindingState::ErrorAfterChecks(_, _), _, _) => error;
    unsupported_pattern_constraint: (BindingState::Unsupported(), _, _) => BindingState::Unsupported();
    append_pattern_check: (BindingState::Ready(scope, steps), actual, expected) =>
        BindingState::Ready(scope, BindingStep::Check(actual, expected, steps));
}

#[k::equation]
#[k::requires(string::eq(IdentifierText(name), "_"))]
fn ignore_pattern_member(
    name: SourceIdentifier,
    state: PatternState,
    k::term![BindChild(name, _, _, state, _)]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    state
}

#[k::equation]
#[k::requires(!string::eq(IdentifierText(name), "_"))]
fn bind_named_pattern(
    name: SourceIdentifier,
    place: Place,
    context: ProductPatternContext,
    state: PatternState,
    id: Int,
    k::term![BindChild(name, place, context, state, id)]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    BindName(name, place, context, state, id)
}

#[k::function(total, internal)]
pub fn UnsupportedBinding(state: k::Term<PatternState>) -> k::Term<PatternState>;

k::equations! {
    for UnsupportedBinding;
    keep_prior_binding_error: (BindingState::Error(reason)) => BindingState::Error(reason);
    keep_prior_binding_error_after_checks: (error @ BindingState::ErrorAfterChecks(_, _)) => error;
    #[k::equation(owise)]
    unmodeled_binding: (_) => BindingState::Unsupported();
}

k::equations! {
    for BindChild;
    #[k::equation(owise)]
    unmodeled_member_pattern: (_, _, _, state, _) => UnsupportedBinding(state);
}

#[k::function(partial, internal)]
pub fn BindName(
    name: k::Term<SourceIdentifier>,
    place: k::Term<Place>,
    context: k::Term<ProductPatternContext>,
    state: k::Term<PatternState>,
    id: k::Term<Int>,
) -> k::Term<PatternState>;

k::equations! {
    for BindName;
    use BindingState::*;
    use Lexical::Scope;
    preserve_binding_error: (_, _, _, Error(reason), _) => Error(reason);
    preserve_error_after_checks: (_, _, _, error @ ErrorAfterChecks(_, _), _) => error;
    preserve_unsupported_binding: (_, _, _, Unsupported(), _) => Unsupported();
    #[k::requires(set::contains(IdentifierText(name), declared))]
    duplicate_let_else_binding: (name, _, PatternContext::LetElse(_, _), Ready(Scope(_, declared), steps), _) =>
        ErrorAfterChecks("duplicate-local", steps);
    #[k::equation(owise)]
    #[k::requires(set::contains(IdentifierText(name), declared))]
    duplicate_pattern_binding: (name, _, _, Ready(Scope(_, declared), _), _) => Error("duplicate-local");
    #[k::requires(!set::contains(IdentifierText(name), declared))]
    bind_projected_member: (name, place, context, Ready(Scope(visible, declared), steps), id) =>
        Ready(Scope(map::update(visible, IdentifierText(name),
                BoundName::Bound(LocalPlace(PatternPublic(context), id), Expected::Inferred(id), PatternMutable(context))),
                set::union(declared, set::item(IdentifierText(name)))),
            BindingStep::Copy(id, place, Expected::Inferred(id), steps));
}
