//! Interpret source type annotations in the shared ground type vocabulary.

use crate::invoke::FindBinding;
use crate::names::IdentifierText;
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Qualified};
use crate::types::{Expected, PreludeOptionType, PreludeResultType};
use k::builtin::{Bool, List, Map, list, map, string};
use starstream_syntax::{Annotation, AnnotationElements, AnnotationItems, PrimitiveType, Scope, ScopedName, SourceIdentifier, TypeAnnotation, UnitExpr};
use starstream_typed_ast::value_type::{AggregateType, Members, ValueType, ValueTypes};

k::sorts! { AnnotationResolution; GenericArgumentResolution; }

#[k::constructors(sort = AnnotationResolution, result = k::KResult, internal)]
pub enum ResolvedAnnotation {
    #[k::syntax("#resolvedAnnotation({ty})")]
    Known { ty: ValueType },
    #[k::syntax("#unresolvedAnnotation({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedAnnotation")]
    Unsupported(),
}

#[k::constructors(sort = GenericArgumentResolution, result = k::KResult, internal)]
pub enum ResolvedGenericArguments {
    #[k::syntax("#genericArguments({values})")]
    Ready { values: List<ValueType> },
    #[k::syntax("#rejectedGenericArguments({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedGenericArguments")]
    Unsupported(),
}

#[k::function(partial, internal)]
pub fn ScopedAnnotation(
    annotation: k::Term<TypeAnnotation>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AnnotationResolution>;

#[k::function(partial, internal)]
pub fn AnnotationBinding(binding: k::Term<Binding>) -> k::Term<AnnotationResolution>;

#[k::function(total, internal)]
pub fn TypeNameOccupied(
    name: k::Term<string::String>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Bool> {
    map::in_keys(Qualified::Type(name), scope) || map::in_keys(Qualified::Abi(name), scope)
}

#[k::function(partial, internal)]
pub fn SourceTypeBinding(
    name: k::Term<string::String>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Binding> {
    if map::in_keys(Qualified::Type(name), scope) {
        FindBinding(scope, Qualified::Type(name))
    } else {
        FindBinding(scope, Qualified::Abi(name))
    }
}

#[k::function(partial, internal)]
pub fn NamespaceTypeBinding(namespace: k::Term<Binding>, name: k::Term<string::String>) -> k::Term<Binding>;

k::equations! {
    for NamespaceTypeBinding;
    namespace_type: (BoundName::Namespace(exports), name) => SourceTypeBinding(name, exports);
}

k::equations! {
    for ScopedAnnotation;
    named_type: (Annotation::Named(name), scope) =>
        AnnotationBinding(SourceTypeBinding(IdentifierText(name), scope));
    qualified_type: (Annotation::QualifiedType(path), scope) => QualifiedAnnotation(path, scope);
    tuple_type: (Annotation::Tuple(first, rest), scope) =>
        ScopedTupleType(ResolveTupleMembers(first, rest, scope));
    generic_type: (Annotation::GenericType(name, args), scope) => ScopedGenericAnnotation(name, args, scope);
    nested_generic_type: (Annotation::NestedGenericType(name, open), scope) =>
        ScopedGenericAnnotation(name, CloseOpenGeneric(open), scope);
    empty_generic_type: (Annotation::EmptyGenericType(name), scope) => EmptyScopedGenericAnnotation(name, scope);
    #[k::equation(owise)]
    ordinary_type: (annotation, _) => ResolvedAnnotation::Known(Annotated(annotation));
}

#[k::function(total, internal)]
pub fn CloseOpenGeneric(open: k::Term<starstream_syntax::OpenGenericElements>) -> k::Term<AnnotationElements>;

k::equations! {
    for CloseOpenGeneric;
    close_tail: (starstream_syntax::OpenGenericItems::Tail(name, args)) =>
        Annotation::GenericType(name, args);
    close_more: (starstream_syntax::OpenGenericItems::More(element, rest)) =>
        AnnotationItems::More(element, CloseOpenGeneric(rest));
}

#[k::function(partial, internal)]
pub fn ResolveTupleMembers(
    first: k::Term<TypeAnnotation>, rest: k::Term<AnnotationElements>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<GenericArgumentResolution> {
    AddGenericArgument(ScopedAnnotation(first, scope), ResolveGenericArguments(rest, scope))
}

#[k::function(total)]
fn TupleTypes(members: k::Term<List<ValueType>>) -> k::Term<ValueTypes>;

k::equations! {
    for TupleTypes;
    next_tuple_type: ([head, rest @ ..]) => Members::More(head, TupleTypes(rest));
    no_tuple_types: ([]) => Members::End();
}

#[k::function(total, internal)]
pub fn ScopedTupleType(members: k::Term<GenericArgumentResolution>) -> k::Term<AnnotationResolution>;

k::equations! {
    for ScopedTupleType;
    checked_tuple_type: (ResolvedGenericArguments::Ready(members)) =>
        ResolvedAnnotation::Known(AggregateType::Tuple(TupleTypes(members)));
    rejected_tuple_type: (ResolvedGenericArguments::Rejected(reason)) => ResolvedAnnotation::Rejected(reason);
    unsupported_tuple_type: (ResolvedGenericArguments::Unsupported()) => ResolvedAnnotation::Unsupported();
}

#[k::function(partial, internal)]
pub fn ScopedGenericAnnotation(
    name: k::Term<ScopedName>, args: k::Term<AnnotationElements>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AnnotationResolution>;

#[k::function(partial, internal)]
pub fn EmptyScopedGenericAnnotation(
    name: k::Term<ScopedName>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AnnotationResolution>;

#[k::equation]
fn local_generic_annotation(
    name: SourceIdentifier, args: AnnotationElements, scope: Map,
    k::term![ScopedGenericAnnotation(name, args, scope)]: k::Term<AnnotationResolution>,
) -> k::Term<AnnotationResolution> {
    ApplyGenericAnnotation(FindBinding(scope, Qualified::Type(IdentifierText(name))), ResolveGenericArguments(args, scope))
}

#[k::equation]
fn local_empty_generic_annotation(
    name: SourceIdentifier, scope: Map,
    k::term![EmptyScopedGenericAnnotation(name, scope)]: k::Term<AnnotationResolution>,
) -> k::Term<AnnotationResolution> {
    ApplyGenericAnnotation(FindBinding(scope, Qualified::Type(IdentifierText(name))), ResolvedGenericArguments::Ready([]))
}

k::equations! {
    for ScopedGenericAnnotation;
    #[k::equation(owise)]
    unsupported_generic_annotation: (_, _, _) => ResolvedAnnotation::Unsupported();
}

k::equations! {
    for EmptyScopedGenericAnnotation;
    #[k::equation(owise)]
    unsupported_empty_generic: (_, _) => ResolvedAnnotation::Unsupported();
}

#[k::function(partial, internal)]
pub fn ResolveGenericArguments(args: k::Term<AnnotationElements>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<GenericArgumentResolution>;

#[k::function(total, internal)]
pub fn AddGenericArgument(head: k::Term<AnnotationResolution>, tail: k::Term<GenericArgumentResolution>) -> k::Term<GenericArgumentResolution>;

#[k::function(total, internal)]
pub fn ApplyGenericAnnotation(binding: k::Term<Binding>, arguments: k::Term<GenericArgumentResolution>) -> k::Term<AnnotationResolution>;

k::equations! {
    for ResolveGenericArguments;
    more_generic_arguments: (AnnotationItems::More(argument, rest), scope) =>
        AddGenericArgument(ScopedAnnotation(argument, scope), ResolveGenericArguments(rest, scope));
    trailing_generic_argument: (AnnotationItems::Trailing(argument), scope) =>
        AddGenericArgument(ScopedAnnotation(argument, scope), ResolvedGenericArguments::Ready([]));
}

#[k::equation]
fn last_generic_argument(
    argument: TypeAnnotation, scope: Map,
    k::term![ResolveGenericArguments(argument, scope)]: k::Term<GenericArgumentResolution>,
) -> k::Term<GenericArgumentResolution> {
    AddGenericArgument(ScopedAnnotation(argument, scope), ResolvedGenericArguments::Ready([]))
}

k::equations! {
    for AddGenericArgument;
    known_generic_argument: (ResolvedAnnotation::Known(value), ResolvedGenericArguments::Ready(rest)) =>
        ResolvedGenericArguments::Ready(list::concat(list::item(value), rest));
    earlier_bad_argument: (ResolvedAnnotation::Rejected(reason), _) => ResolvedGenericArguments::Rejected(reason);
    unsupported_argument: (ResolvedAnnotation::Unsupported(), _) => ResolvedGenericArguments::Unsupported();
    #[k::equation(owise)]
    later_bad_argument: (_, rest) => rest;
}

k::equations! {
    for ApplyGenericAnnotation;
    applied_option: (BoundName::PreludeOption(), ResolvedGenericArguments::Ready([payload])) =>
        ResolvedAnnotation::Known(PreludeOptionType(payload));
    applied_result: (BoundName::PreludeResult(), ResolvedGenericArguments::Ready([ok, err])) =>
        ResolvedAnnotation::Known(PreludeResultType(ok, err));
    #[k::requires(list::size(values) != 1)]
    wrong_option_arity: (BoundName::PreludeOption(), ResolvedGenericArguments::Ready(values)) =>
        ResolvedAnnotation::Rejected("generic-arity");
    #[k::requires(list::size(values) != 2)]
    wrong_result_arity: (BoundName::PreludeResult(), ResolvedGenericArguments::Ready(values)) =>
        ResolvedAnnotation::Rejected("generic-arity");
    rejected_generic_argument: (_, ResolvedGenericArguments::Rejected(reason)) => ResolvedAnnotation::Rejected(reason);
    #[k::equation(owise)]
    unknown_generic_declaration: (_, _) => ResolvedAnnotation::Unsupported();
}

#[k::function(partial, internal)]
pub fn QualifiedAnnotation(
    path: k::Term<starstream_syntax::QualifiedName>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AnnotationResolution>;

#[k::equation]
#[k::requires(map::in_keys(Qualified::Namespace(IdentifierText(prefix)), scope))]
fn known_type_namespace(
    prefix: SourceIdentifier, name: SourceIdentifier, scope: Map,
    k::term![QualifiedAnnotation(Scope::Qualified(prefix, name), scope)]: k::Term<AnnotationResolution>,
) -> k::Term<AnnotationResolution> {
    AnnotationBinding(NamespaceTypeBinding(
        map::get(scope, Qualified::Namespace(IdentifierText(prefix))), IdentifierText(name)))
}

#[k::equation]
#[k::requires(!map::in_keys(Qualified::Namespace(IdentifierText(prefix)), scope))]
fn unknown_type_namespace(
    prefix: SourceIdentifier, name: SourceIdentifier, scope: Map,
    k::term![QualifiedAnnotation(Scope::Qualified(prefix, name), scope)]: k::Term<AnnotationResolution>,
) -> k::Term<AnnotationResolution> {
    ResolvedAnnotation::Rejected("unknown-namespace")
}

k::equations! {
    for QualifiedAnnotation;
    #[k::equation(owise)]
    deeper_type_namespace: (_, _) => ResolvedAnnotation::Unsupported();
}

k::equations! {
    for AnnotationBinding;
    selected_type: (BoundName::Bound(BindingPlace::Type(), Expected::Fixed(ty), _)) =>
        ResolvedAnnotation::Known(ty);
    selected_abi: (BoundName::Bound(BindingPlace::AbiDeclaration(_), Expected::Fixed(ty @ AggregateType::Abi(_)), _)) =>
        ResolvedAnnotation::Known(ty);
    unapplied_option_type: (BoundName::PreludeOption()) => ResolvedAnnotation::Rejected("generic-arity");
    unapplied_result_type: (BoundName::PreludeResult()) => ResolvedAnnotation::Rejected("generic-arity");
    no_such_type: (BoundName::Missing()) => ResolvedAnnotation::Rejected("unknown-parameter-type");
}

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
