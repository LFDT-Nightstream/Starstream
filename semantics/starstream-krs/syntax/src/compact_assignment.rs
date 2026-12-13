//! The scanner keeps >= atomic. At the end of a binding annotation this
//! production owns both the generic closer and the assignment marker.

use crate::{
    Annotation, AnnotationElements, Block, Body, BracedBlock, LiteralBinding, ScalarBinding,
    ScalarLiteral, ScopedName, SourceExpr, SourceIdentifier, TupleBinding, TupleBindingMode,
    TupleBindingModifier, TupleModifier, TypeAnnotation, pattern::DestructuringPattern,
};

k::sorts! {
    CompactAssignment;
    CompactAssignmentHead;
    CompactAssignmentTail;
}

#[k::constructors(sort = CompactAssignment, result = k::KResult)]
pub enum AssignedGeneric {
    #[k::syntax("{name}<{arguments}>=")]
    WithArguments {
        name: ScopedName,
        arguments: AnnotationElements,
    },
    #[k::syntax("{name}< >=")]
    Empty { name: ScopedName },
}

#[k::constructors(sort = CompactAssignmentHead, result = k::KResult)]
pub enum CompactHead {
    #[k::syntax("{mode} {name}: {assignment}")]
    Name {
        mode: TupleBindingMode,
        name: SourceIdentifier,
        assignment: CompactAssignment,
    },
    #[k::syntax("{mode} {pattern}: {assignment}")]
    Product {
        mode: TupleBindingMode,
        pattern: DestructuringPattern,
        assignment: CompactAssignment,
    },
    #[k::syntax("{mode} {pattern}: {assignment}")]
    Literal {
        mode: TupleBindingMode,
        pattern: ScalarLiteral,
        assignment: CompactAssignment,
    },
}

#[k::constructors(sort = Body, result = k::KResult)]
#[k::precedence((Last, FallbackLast) > right (Then, FallbackThen))]
pub enum CompactStatement {
    #[k::syntax("{head} {value};")]
    #[k::desugar]
    Last {
        head: CompactAssignmentHead,
        value: SourceExpr,
    },
    #[k::syntax("{head} {value}; {next}")]
    #[k::desugar]
    Then {
        head: CompactAssignmentHead,
        value: SourceExpr,
        next: Body,
    },
    #[k::syntax("{head} {value} else {fallback};", avoid)]
    #[k::desugar]
    FallbackLast {
        head: CompactAssignmentHead,
        value: SourceExpr,
        fallback: BracedBlock,
    },
    #[k::syntax("{head} {value} else {fallback}; {next}", avoid)]
    #[k::desugar]
    FallbackThen {
        head: CompactAssignmentHead,
        value: SourceExpr,
        fallback: BracedBlock,
        next: Body,
    },
}

#[k::constructors(sort = CompactAssignmentTail, result = k::KResult)]
pub enum CompactTail {
    #[k::syntax("#compactLast", internal)]
    Last(),
    #[k::syntax("#compactThen({next})", internal)]
    Then { next: Body },
    #[k::syntax("#compactFallbackLast({fallback})", internal)]
    FallbackLast { fallback: BracedBlock },
    #[k::syntax("#compactFallbackThen({fallback}, {next})", internal)]
    FallbackThen { fallback: BracedBlock, next: Body },
}

#[k::desugar]
fn last(k::term![CompactStatement::Last(head, value)]: k::Term<Body>) -> k::Term<Body> {
    ElaborateCompact(head, value, CompactTail::Last())
}

#[k::desugar]
fn then(k::term![CompactStatement::Then(head, value, next)]: k::Term<Body>) -> k::Term<Body> {
    ElaborateCompact(head, value, CompactTail::Then(next))
}

#[k::desugar]
fn fallback_last(
    k::term![CompactStatement::FallbackLast(head, value, fallback)]: k::Term<Body>,
) -> k::Term<Body> {
    ElaborateCompact(head, value, CompactTail::FallbackLast(fallback))
}

#[k::desugar]
fn fallback_then(
    k::term![CompactStatement::FallbackThen(head, value, fallback, next)]: k::Term<Body>,
) -> k::Term<Body> {
    ElaborateCompact(head, value, CompactTail::FallbackThen(fallback, next))
}

#[k::function(total, internal)]
pub fn CompactAnnotation(assignment: k::Term<CompactAssignment>) -> k::Term<TypeAnnotation>;

#[k::function(total, internal)]
pub fn ElaborateCompact(
    head: k::Term<CompactAssignmentHead>,
    value: k::Term<SourceExpr>,
    tail: k::Term<CompactAssignmentTail>,
) -> k::Term<Body>;

#[k::function(total, internal)]
pub fn ElaborateCompactName(
    mode: k::Term<TupleBindingMode>,
    name: k::Term<SourceIdentifier>,
    ty: k::Term<TypeAnnotation>,
    value: k::Term<SourceExpr>,
    tail: k::Term<CompactAssignmentTail>,
) -> k::Term<Body>;

#[k::function(total, internal)]
pub fn ElaborateCompactProduct(
    mode: k::Term<TupleBindingMode>,
    pattern: k::Term<DestructuringPattern>,
    ty: k::Term<TypeAnnotation>,
    value: k::Term<SourceExpr>,
    tail: k::Term<CompactAssignmentTail>,
) -> k::Term<Body>;

#[k::function(total, internal)]
pub fn ElaborateCompactLiteral(
    mode: k::Term<TupleBindingMode>,
    pattern: k::Term<ScalarLiteral>,
    ty: k::Term<TypeAnnotation>,
    value: k::Term<SourceExpr>,
    tail: k::Term<CompactAssignmentTail>,
) -> k::Term<Body>;

k::equations! {
    for CompactAnnotation;
    generic: (AssignedGeneric::WithArguments(name, arguments)) => Annotation::GenericType(name, arguments);
    empty: (AssignedGeneric::Empty(name)) => Annotation::EmptyGenericType(name);
}

k::equations! {
    for ElaborateCompact;
    name: (CompactHead::Name(mode, name, assignment), value, tail) =>
        ElaborateCompactName(mode, name, CompactAnnotation(assignment), value, tail);
    product: (CompactHead::Product(mode, pattern, assignment), value, tail) =>
        ElaborateCompactProduct(mode, pattern, CompactAnnotation(assignment), value, tail);
    literal: (CompactHead::Literal(mode, pattern, assignment), value, tail) =>
        ElaborateCompactLiteral(mode, pattern, CompactAnnotation(assignment), value, tail);
}

k::equations! {
    for ElaborateCompactName;
    name_private_last: (TupleBinding::PrivateTupleBinding(), name, ty, value, CompactTail::Last()) =>
        Block::LetTypedLast(name, ty, value);
    name_private_then: (TupleBinding::PrivateTupleBinding(), name, ty, value, CompactTail::Then(next)) =>
        Block::LetTyped(name, ty, value, next);
    name_mutable_last: (TupleBinding::PrivateMutableTupleBinding(), name, ty, value, CompactTail::Last()) =>
        Block::LetMutableTypedLast(name, ty, value);
    name_mutable_then: (TupleBinding::PrivateMutableTupleBinding(), name, ty, value, CompactTail::Then(next)) =>
        Block::LetMutableTyped(name, ty, value, next);
    name_public_last: (TupleBinding::PublicTupleBinding(), name, ty, value, CompactTail::Last()) =>
        Block::LetPublicTypedLast(name, ty, value);
    name_public_then: (TupleBinding::PublicTupleBinding(), name, ty, value, CompactTail::Then(next)) =>
        Block::LetPublicTyped(name, ty, value, next);
    name_public_mutable_last: (TupleBinding::PublicMutableTupleBinding(), name, ty, value, CompactTail::Last()) =>
        Block::LetPublicMutableTypedLast(name, ty, value);
    name_public_mutable_then: (TupleBinding::PublicMutableTupleBinding(), name, ty, value, CompactTail::Then(next)) =>
        Block::LetPublicMutableTyped(name, ty, value, next);
    name_fallback_last: (mode, name, ty, value, CompactTail::FallbackLast(fallback)) =>
        Block::LetElseNameLast(mode, ScalarBinding::AnnotatedBindingName(name, ty), value, fallback);
    name_fallback_then: (mode, name, ty, value, CompactTail::FallbackThen(fallback, next)) =>
        Block::LetElseName(mode, ScalarBinding::AnnotatedBindingName(name, ty), value, fallback, next);
}

k::equations! {
    for ElaborateCompactProduct;
    product_last: (mode, pattern, ty, value, CompactTail::Last()) =>
        Block::LetAnnotatedProductLast(mode, pattern, ty, value);
    product_then: (mode, pattern, ty, value, CompactTail::Then(next)) =>
        Block::LetAnnotatedProduct(mode, pattern, ty, value, next);
    product_fallback_last: (mode, pattern, ty, value, CompactTail::FallbackLast(fallback)) =>
        Block::LetElseAnnotatedProductLast(mode, pattern, ty, value, fallback);
    product_fallback_then: (mode, pattern, ty, value, CompactTail::FallbackThen(fallback, next)) =>
        Block::LetElseAnnotatedProduct(mode, pattern, ty, value, fallback, next);
}

k::equations! {
    for ElaborateCompactLiteral;
    literal_last: (mode, pattern, ty, value, CompactTail::Last()) =>
        Block::LetLiteralLast(mode, LiteralBinding::AnnotatedBindingLiteral(pattern, ty), value);
    literal_then: (mode, pattern, ty, value, CompactTail::Then(next)) =>
        Block::LetLiteral(mode, LiteralBinding::AnnotatedBindingLiteral(pattern, ty), value, next);
    literal_fallback_last: (TupleBinding::PrivateTupleBinding(), pattern, ty, value, CompactTail::FallbackLast(fallback)) =>
        Block::LetElseTypedLast(pattern, ty, value, fallback);
    literal_fallback_then: (TupleBinding::PrivateTupleBinding(), pattern, ty, value, CompactTail::FallbackThen(fallback, next)) =>
        Block::LetElseTyped(pattern, ty, value, fallback, next);
    literal_mutable_fallback_last: (TupleBinding::PrivateMutableTupleBinding(), pattern, ty, value, CompactTail::FallbackLast(fallback)) =>
        Block::LetElseModifiedLiteralLast(TupleModifier::MutableTupleModifier(), LiteralBinding::AnnotatedBindingLiteral(pattern, ty), value, fallback);
    literal_mutable_fallback_then: (TupleBinding::PrivateMutableTupleBinding(), pattern, ty, value, CompactTail::FallbackThen(fallback, next)) =>
        Block::LetElseModifiedLiteral(TupleModifier::MutableTupleModifier(), LiteralBinding::AnnotatedBindingLiteral(pattern, ty), value, fallback, next);
    literal_public_fallback_last: (TupleBinding::PublicTupleBinding(), pattern, ty, value, CompactTail::FallbackLast(fallback)) =>
        Block::LetElseModifiedLiteralLast(TupleModifier::PublicTupleModifier(), LiteralBinding::AnnotatedBindingLiteral(pattern, ty), value, fallback);
    literal_public_fallback_then: (TupleBinding::PublicTupleBinding(), pattern, ty, value, CompactTail::FallbackThen(fallback, next)) =>
        Block::LetElseModifiedLiteral(TupleModifier::PublicTupleModifier(), LiteralBinding::AnnotatedBindingLiteral(pattern, ty), value, fallback, next);
    literal_public_mutable_fallback_last: (TupleBinding::PublicMutableTupleBinding(), pattern, ty, value, CompactTail::FallbackLast(fallback)) =>
        Block::LetElseModifiedLiteralLast(TupleModifier::PublicMutableTupleModifier(), LiteralBinding::AnnotatedBindingLiteral(pattern, ty), value, fallback);
    literal_public_mutable_fallback_then: (TupleBinding::PublicMutableTupleBinding(), pattern, ty, value, CompactTail::FallbackThen(fallback, next)) =>
        Block::LetElseModifiedLiteral(TupleModifier::PublicMutableTupleModifier(), LiteralBinding::AnnotatedBindingLiteral(pattern, ty), value, fallback, next);
}
