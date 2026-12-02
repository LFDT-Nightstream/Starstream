//! Interpret source type annotations in the shared ground type vocabulary.

use starstream_syntax::{Annotation, AnnotationElements, AnnotationItems, PrimitiveType, TypeAnnotation, UnitExpr};
use starstream_typed_ast::value_type::{AggregateType, Members, ValueType, ValueTypes};

#[k::function(partial, internal)]
pub fn Annotated(ty: k::Term<TypeAnnotation>) -> k::Term<ValueType>;

#[k::function(partial, internal)]
pub fn AnnotatedElements(elements: k::Term<AnnotationElements>) -> k::Term<ValueTypes>;

#[k::equation]
fn primitive_annotation(
    ty: PrimitiveType,
    k::term![Annotated(ty)]: k::Term<ValueType>,
) -> k::Term<ValueType> {
    ty
}

#[k::equation]
fn unit_annotation(
    ty: UnitExpr,
    k::term![Annotated(ty)]: k::Term<ValueType>,
) -> k::Term<ValueType> {
    AggregateType::Unit()
}

k::equations! {
    for Annotated;
    tuple_annotation: (Annotation::Tuple(first, rest)) =>
        AggregateType::Tuple(Members::More(Annotated(first), AnnotatedElements(rest)));
}

k::equations! {
    for AnnotatedElements;
    annotate_next_member: (AnnotationItems::More(element, rest)) =>
        Members::More(Annotated(element), AnnotatedElements(rest));
    annotate_trailing_member: (AnnotationItems::Trailing(element)) =>
        Members::More(Annotated(element), Members::End());
}

#[k::equation]
fn annotate_last_member(
    element: TypeAnnotation,
    k::term![AnnotatedElements(element)]: k::Term<ValueTypes>,
) -> k::Term<ValueTypes> {
    Members::More(Annotated(element), Members::End())
}
