//! Structural type unification with a separate integer constraint on inference variables.

use starstream_syntax::{Integer, IntegerType, Type};
use starstream_typed_ast::value_type::{AggregateType, Members, ValueType, ValueTypes};
use k::builtin::{Bool, Int, Map, Set, kequal, map, set, string};

k::sorts! { TypeRef; TypeRefs; Substitution; Solution; }

#[k::constructors(sort = TypeRef, result = k::KResult, internal)]
pub enum Expected {
    #[k::syntax("#fixed({ty})")]
    Fixed { ty: ValueType },
    #[k::syntax("#inferred({id})")]
    Inferred { id: Int },
    #[k::syntax("#product({members})")]
    Product { members: TypeRefs },
}

#[k::constructors(sort = TypeRefs, result = k::KResult, internal)]
pub enum RefMembers {
    #[k::syntax("#typeMember({head}, {rest})")]
    More { head: TypeRef, rest: TypeRefs },
    #[k::syntax("#endTypeMembers")]
    End(),
}

#[k::constructors(sort = Substitution, result = k::KResult, internal)]
pub enum Types {
    #[k::syntax("#substitution({bindings}, {integers})")]
    Substitution {
        bindings: Map<Int, TypeRef>,
        integers: Set<Int>,
    },
}

#[k::constructors(sort = Solution, result = k::KResult, internal)]
pub enum Solved {
    #[k::syntax("#solved({types})")]
    Yes { types: Substitution },
    #[k::syntax("#typeError({reason})")]
    Error { reason: string::String },
}

#[k::function(total, internal)]
pub fn Empty() -> k::Term<Solution> {
    Solved::Yes(Types::Substitution(map::empty(), set::empty()))
}

#[k::function(partial, internal)]
pub fn Walk(ty: k::Term<TypeRef>, bindings: k::Term<Map<Int, TypeRef>>) -> k::Term<TypeRef>;

#[k::function(partial, internal)]
pub fn Shape(members: k::Term<ValueTypes>) -> k::Term<TypeRefs>;

k::equations! {
    for Walk;
    use Expected::*;
    #[k::requires(map::in_keys(id, bindings))]
    linked_variable: (Inferred(id), bindings) => Walk(map::get(bindings, id), bindings);
    #[k::requires(!map::in_keys(id, bindings))]
    unbound_variable: (Inferred(id), bindings) => Inferred(id);
    annotated_product: (Fixed(AggregateType::Tuple(members)), _) => Product(Shape(members));
    already_a_product: (Product(members), _) => Product(members);
    #[k::equation(owise)]
    concrete_type: (ty, _) => ty;
}

k::equations! {
    for Shape;
    annotated_member: (Members::More(head, rest)) => RefMembers::More(Expected::Fixed(head), Shape(rest));
    all_annotated_members: (Members::End()) => RefMembers::End();
}

#[k::function(partial, internal)]
pub fn RequireInteger(ty: k::Term<TypeRef>, solution: k::Term<Solution>) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn MarkInteger(ty: k::Term<TypeRef>, types: k::Term<Substitution>) -> k::Term<Solution>;

k::equations! {
    for RequireInteger;
    preserve_constraint_error: (_, Solved::Error(reason)) => Solved::Error(reason);
    require_integer_type: (ty, Solved::Yes(Types::Substitution(bindings, integers))) =>
        MarkInteger(Walk(ty, bindings), Types::Substitution(bindings, integers));
}

k::equations! {
    for MarkInteger;
    mark_variable_integer: (Expected::Inferred(id), Types::Substitution(bindings, integers)) =>
        Solved::Yes(Types::Substitution(bindings, set::union(integers, set::item(id))));
    #[k::equation(owise)]
    non_integer_type: (_, _) => Solved::Error("type-mismatch");
}

#[k::equation]
fn confirm_integer(
    width: IntegerType,
    types: Substitution,
    k::term![MarkInteger(Expected::Fixed(width), types)]: k::Term<Solution>,
) -> k::Term<Solution> {
    Solved::Yes(types)
}

#[k::function(partial, internal)]
pub fn RequireComparable(ty: k::Term<TypeRef>, solution: k::Term<Solution>) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn CompareType(ty: k::Term<TypeRef>, types: k::Term<Substitution>) -> k::Term<Solution>;

k::equations! {
    for RequireComparable;
    preserve_equality_error: (_, Solved::Error(reason)) => Solved::Error(reason);
    check_primitive_equality: (ty, Solved::Yes(Types::Substitution(bindings, integers))) =>
        CompareType(Walk(ty, bindings), Types::Substitution(bindings, integers));
}

k::equations! {
    for CompareType;
    boolean_equality: (Expected::Fixed(Type::Bool()), types) => Solved::Yes(types);
    #[k::equation(owise)]
    integer_equality: (ty, types) => MarkInteger(ty, types);
}

#[k::function(partial, internal)]
pub fn Equate(
    left: k::Term<TypeRef>,
    right: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn Unify(
    left: k::Term<TypeRef>,
    right: k::Term<TypeRef>,
    types: k::Term<Substitution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn UnifyMembers(
    left: k::Term<TypeRefs>,
    right: k::Term<TypeRefs>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

k::equations! {
    for Equate;
    preserve_type_error: (_, _, Solved::Error(reason)) => Solved::Error(reason);
    equate_representatives: (left, right, Solved::Yes(Types::Substitution(bindings, integers))) =>
        Unify(Walk(left, bindings), Walk(right, bindings), Types::Substitution(bindings, integers));
}

k::equations! {
    for Unify;
    use Expected::*;
    #[k::requires(left == right)]
    equal_variables: (Inferred(left), Inferred(right), types) => Solved::Yes(types);
    #[k::requires(left != right)]
    link_distinct_variables: (Inferred(left), Inferred(right), types) => Bind(left, Inferred(right), types);
    bind_primitive_left: (Inferred(id), Fixed(ty), types) => Bind(id, Fixed(ty), types);
    bind_primitive_right: (Fixed(ty), Inferred(id), types) => Bind(id, Fixed(ty), types);
    bind_product_left: (Inferred(id), Product(members), types) => Bind(id, Product(members), types);
    bind_product_right: (Product(members), Inferred(id), types) => Bind(id, Product(members), types);
    #[k::requires(kequal::eq(left, right))]
    equal_primitives: (Fixed(left), Fixed(right), types) => Solved::Yes(types);
    equal_products: (Product(left), Product(right), types) => UnifyMembers(left, right, Solved::Yes(types));
    #[k::equation(owise)]
    incompatible_type_shapes: (_, _, _) => Solved::Error("type-mismatch");
}

k::equations! {
    for UnifyMembers;
    use RefMembers::*;
    unify_members: (More(left, left_rest), More(right, right_rest), solution) =>
        UnifyMembers(left_rest, right_rest, Equate(left, right, solution));
    same_arity: (End(), End(), solution) => solution;
    #[k::equation(owise)]
    different_arity: (_, _, _) => Solved::Error("type-mismatch");
}

#[k::function(partial, internal)]
pub fn Bind(
    id: k::Term<Int>,
    ty: k::Term<TypeRef>,
    types: k::Term<Substitution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn Store(
    id: k::Term<Int>,
    ty: k::Term<TypeRef>,
    solution: k::Term<Solution>,
) -> k::Term<Solution>;

#[k::function(partial, internal)]
pub fn Occurs(
    id: k::Term<Int>,
    ty: k::Term<TypeRef>,
    bindings: k::Term<Map<Int, TypeRef>>,
) -> k::Term<Bool>;

#[k::function(partial, internal)]
pub fn OccursInMembers(
    id: k::Term<Int>,
    members: k::Term<TypeRefs>,
    bindings: k::Term<Map<Int, TypeRef>>,
) -> k::Term<Bool>;

k::equations! {
    for Bind;
    use Types::Substitution;
    #[k::requires(set::contains(id, integers))]
    bind_integer_variable: (id, ty, Substitution(bindings, integers)) =>
        Store(id, ty, MarkInteger(ty, Substitution(bindings, integers)));
    #[k::requires(!set::contains(id, integers))]
    bind_unrestricted_variable: (id, ty, Substitution(bindings, integers)) =>
        Store(id, ty, Solved::Yes(Substitution(bindings, integers)));
}

k::equations! {
    for Store;
    use Types::Substitution;
    do_not_bind_invalid_type: (_, _, Solved::Error(reason)) => Solved::Error(reason);
    #[k::requires(Occurs(id, ty, bindings))]
    reject_recursive_type: (id, ty, Solved::Yes(Substitution(bindings, _))) =>
        Solved::Error("type-mismatch");
    #[k::requires(!Occurs(id, ty, bindings))]
    record_type: (id, ty, Solved::Yes(Substitution(bindings, integers))) =>
        Solved::Yes(Substitution(map::update(bindings, id, ty), integers));
}

k::equations! {
    for Occurs;
    use Expected::*;
    no_variable_in_primitive: (_, Fixed(_), _) => false;
    check_product_members: (id, Product(members), bindings) => OccursInMembers(id, members, bindings);
    #[k::requires(map::in_keys(other, bindings))]
    follow_bound_type: (id, Inferred(other), bindings) => Occurs(id, map::get(bindings, other), bindings);
    #[k::requires(!map::in_keys(other, bindings))]
    compare_variable: (id, Inferred(other), bindings) => id == other;
}

k::equations! {
    for OccursInMembers;
    find_variable: (id, RefMembers::More(head, rest), bindings) =>
        Occurs(id, head, bindings) || OccursInMembers(id, rest, bindings);
    no_more_members: (_, RefMembers::End(), _) => false;
}

#[k::function(partial, internal)]
pub fn Resolved(ty: k::Term<TypeRef>, types: k::Term<Substitution>) -> k::Term<ValueType>;

#[k::function(partial, internal)]
pub fn Ground(ty: k::Term<TypeRef>, types: k::Term<Substitution>) -> k::Term<ValueType>;

#[k::function(partial, internal)]
pub fn ResolvedMembers(
    members: k::Term<TypeRefs>,
    types: k::Term<Substitution>,
) -> k::Term<ValueTypes>;

k::equations! {
    for Resolved;
    resolve_outer_type: (ty, Types::Substitution(bindings, integers)) =>
        Ground(Walk(ty, bindings), Types::Substitution(bindings, integers));
}

k::equations! {
    for Ground;
    ground_primitive: (Expected::Fixed(ty), _) => ty;
    ground_tuple: (Expected::Product(members), types) => AggregateType::Tuple(ResolvedMembers(members, types));
    #[k::requires(set::contains(id, integers))]
    default_integer_only: (Expected::Inferred(id), Types::Substitution(_, integers)) => Integer::I64();
}

k::equations! {
    for ResolvedMembers;
    ground_each_member: (RefMembers::More(head, rest), types) =>
        Members::More(Resolved(head, types), ResolvedMembers(rest, types));
    all_members_grounded: (RefMembers::End(), _) => Members::End();
}
