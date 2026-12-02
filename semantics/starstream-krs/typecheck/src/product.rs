//! Check tuples and irrefutable structural bindings.

use crate::names::IdentifierText;
use crate::plan::{Binding, BindingPlace, BodyDestination, BoundName, Child, Collect, Lexical, Pending, Place, Plan, PlanBody, PlanValue, Scope};
use crate::types::{Equate, Expected, RefMembers, Solution, TypeRef, TypeRefs};
use k::builtin::{Bool, Int, Map, map, set, string};
use starstream_syntax::{
    BindingElements, BindingItems, BindingPattern, Body, SourceExpr, SourceIdentifier, TupleElements,
    TupleExpr, TupleItems, TuplePattern, TuplePatternSyntax, TupleSyntax, UnitExpr,
};
use starstream_typed_ast::value_type::AggregateType;

k::sorts! { ProductPlan; PatternState; PatternSteps; }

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
    scope: k::Term<Map<SourceIdentifier, Binding>>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

#[k::function(partial, internal)]
pub fn PlanElements(
    elements: k::Term<TupleElements>,
    scope: k::Term<Map<SourceIdentifier, Binding>>,
    id: k::Term<Int>,
) -> k::Term<ProductPlan>;

#[k::function(partial, internal)]
pub fn PlanMember(
    value: k::Term<SourceExpr>,
    rest: k::Term<ProductPlan>,
    scope: k::Term<Map<SourceIdentifier, Binding>>,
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
    scope: Map,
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
    #[k::syntax("#patternConstraint({subject}, {pattern}, {previous})")]
    Check {
        subject: TypeRef,
        pattern: TypeRef,
        previous: PatternSteps,
    },
    #[k::syntax("#noBindingSteps")]
    End(),
}

#[k::function(partial, internal)]
pub fn PlanProductBinding(
    pattern: k::Term<TuplePattern>,
    mutable: k::Term<Bool>,
    value: k::Term<SourceExpr>,
    next: k::Term<Body>,
    destination: k::Term<BodyDestination>,
    scope: k::Term<Scope>,
    id: k::Term<Int>,
) -> k::Term<Plan>;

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
    save_destructured_value: (pattern, mutable, value, next, destination, Scope(visible, declared), id) =>
        Pending::Write(id, PlanValue(value, Expected::Inferred(id), visible, Child(id, 1)),
            PlanBoundBody(BindProduct(pattern, Expected::Inferred(id), BindingPlace::Local(id), mutable,
                BindingState::Ready(Scope(visible, declared), BindingStep::End()), Child(id, 2)),
                next, destination, Child(id, 3)));
}

k::equations! {
    for PlanBoundBody;
    plan_pattern_continuation: (BindingState::Ready(scope, steps), next, destination, id) =>
        ApplyBindingSteps(steps, PlanBody(next, destination, scope, id));
    failed_pattern_binding: (BindingState::Error(reason), _, _, _) => Pending::Error(reason);
}

k::equations! {
    for ApplyBindingSteps;
    project_binding: (BindingStep::Copy(slot, place, ty, previous), body) =>
        ApplyBindingSteps(previous, Pending::Write(slot, Pending::Reference(place, ty, ty), body));
    validate_binding: (BindingStep::Check(actual, expected, previous), body) =>
        ApplyBindingSteps(previous, Pending::CheckBindingType(actual, expected, body));
    all_bindings_ready: (BindingStep::End(), body) => body;
}

#[k::function(partial, internal)]
pub fn BindProduct(
    pattern: k::Term<TuplePattern>,
    ty: k::Term<TypeRef>,
    place: k::Term<Place>,
    mutable: k::Term<Bool>,
    state: k::Term<PatternState>,
    id: k::Term<Int>,
) -> k::Term<PatternState>;

#[k::function(partial, internal)]
pub fn BindingTypes(elements: k::Term<BindingElements>, id: k::Term<Int>) -> k::Term<TypeRefs>;

#[k::function(partial, internal)]
pub fn BindChildren(
    elements: k::Term<BindingElements>,
    place: k::Term<Place>,
    index: k::Term<Int>,
    mutable: k::Term<Bool>,
    state: k::Term<PatternState>,
    id: k::Term<Int>,
) -> k::Term<PatternState>;

#[k::function(partial, internal)]
pub fn BindChild(
    pattern: k::Term<BindingPattern>,
    place: k::Term<Place>,
    mutable: k::Term<Bool>,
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
    destructure_product: (TuplePatternSyntax::Tuple(first, rest), ty, place, mutable, state, id) =>
        BindChildren(rest, place, 1, mutable,
            BindChild(first, BindingPlace::Element(place, 0), mutable,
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
    bind_next_member: (BindingItems::More(member, rest), place, index, mutable, state, id) =>
        BindChildren(rest, place, index + 1, mutable,
            BindChild(member, BindingPlace::Element(place, index), mutable, state, Child(id, 1)), Child(id, 2));
    bind_trailing_member: (BindingItems::Trailing(member), place, index, mutable, state, id) =>
        BindChild(member, BindingPlace::Element(place, index), mutable, state, Child(id, 1));
}

#[k::equation]
fn bind_last_member(
    member: BindingPattern,
    place: Place,
    index: Int,
    mutable: Bool,
    state: PatternState,
    id: Int,
    k::term![BindChildren(member, place, index, mutable, state, id)]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    BindChild(
        member,
        BindingPlace::Element(place, index),
        mutable,
        state,
        Child(id, 1),
    )
}

#[k::equation]
fn bind_nested_tuple(
    pattern: TuplePattern,
    place: Place,
    mutable: Bool,
    state: PatternState,
    id: Int,
    k::term![BindChild(pattern, place, mutable, state, id)]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    BindProduct(pattern, Expected::Inferred(id), place, mutable, state, id)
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

k::equations! {
    for PatternConstraint;
    keep_pattern_error: (BindingState::Error(reason), _, _) => BindingState::Error(reason);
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
    mutable: Bool,
    state: PatternState,
    id: Int,
    k::term![BindChild(name, place, mutable, state, id)]: k::Term<PatternState>,
) -> k::Term<PatternState> {
    BindName(name, place, mutable, state, id)
}

#[k::function(partial, internal)]
pub fn BindName(
    name: k::Term<SourceIdentifier>,
    place: k::Term<Place>,
    mutable: k::Term<Bool>,
    state: k::Term<PatternState>,
    id: k::Term<Int>,
) -> k::Term<PatternState>;

k::equations! {
    for BindName;
    use BindingState::*;
    use Lexical::Scope;
    preserve_binding_error: (_, _, _, Error(reason), _) => Error(reason);
    #[k::requires(set::contains(name, declared))]
    duplicate_pattern_binding: (name, _, _, Ready(Scope(_, declared), _), _) => Error("duplicate-local");
    #[k::requires(!set::contains(name, declared))]
    bind_projected_member: (name, place, mutable, Ready(Scope(visible, declared), steps), id) =>
        Ready(Scope(map::update(visible, name,
                BoundName::Bound(BindingPlace::Local(id), Expected::Inferred(id), mutable)),
                set::union(declared, set::item(name))),
            BindingStep::Copy(id, place, Expected::Inferred(id), steps));
}
