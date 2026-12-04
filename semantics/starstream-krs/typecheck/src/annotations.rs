//! Interpret source type annotations in the shared ground type vocabulary.

use crate::invoke::FindBinding;
use crate::names::IdentifierText;
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Qualified};
use crate::types::{Expected, PreludeOptionType, PreludeResultType, PreludeShape, RecordFieldLayout, RefMembers, SourceRecordField, TypeRef, TypeRefs};
use k::builtin::{Bool, List, Map, list, map, string};
use starstream_syntax::{Annotation, AnnotationElements, AnnotationItems, PrimitiveType, Scope, ScopedName, SourceIdentifier, TypeAnnotation, UnitExpr};
use starstream_typed_ast::value_type::{AggregateType, Members, ValueType, ValueTypes};

k::sorts! { AnnotationResolution; GenericArgumentResolution; }

#[k::constructors(sort = AnnotationResolution, result = k::KResult, internal)]
pub enum ResolvedAnnotation {
    #[k::syntax("#resolvedAnnotation({ty})")]
    Known { ty: ValueType },
    #[k::syntax("#resolvedEnumFormalAnnotation({reference}, {layout})")]
    DeclaredEnum { reference: crate::types::TypeRef, layout: ValueType },
    #[k::syntax("#resolvedNamedRecordAnnotation({name}, {fields})")]
    NamedRecord { name: string::String, fields: List<SourceRecordField> },
    #[k::syntax("#resolvedSourceTupleAnnotation({members}, {layout})")]
    SourceTuple { members: TypeRefs, layout: ValueTypes },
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

#[k::function(partial, internal)]
pub fn ScopedValueAnnotation(
    annotation: k::Term<TypeAnnotation>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AnnotationResolution>;

k::equations! {
    for ScopedValueAnnotation;
    source_name_annotation: (Annotation::Named(name), scope) =>
        ValueAnnotationBinding(SourceTypeBinding(IdentifierText(name), scope), true, false);
    source_qualified_annotation: (Annotation::QualifiedType(path), scope) =>
        QualifiedAnnotationWithOrigin(path, scope, true, false);
    #[k::equation(owise)]
    source_structural_annotation: (annotation, scope) => ScopedAnnotation(annotation, scope);
}

#[k::function(partial, internal)]
pub fn ScopedFormalAnnotation(
    annotation: k::Term<TypeAnnotation>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AnnotationResolution>;

k::equations! {
    for ScopedFormalAnnotation;
    declared_name_formal_annotation: (Annotation::Named(name), scope) =>
        ValueAnnotationBinding(SourceTypeBinding(IdentifierText(name), scope), true, true);
    qualified_declared_formal_annotation: (Annotation::QualifiedType(path), scope) =>
        QualifiedAnnotationWithOrigin(path, scope, true, true);
    #[k::equation(owise)]
    existing_structural_formal_annotation: (annotation, scope) => ScopedValueAnnotation(annotation, scope);
}

// The source-layout view is used for declared aggregate members.

#[k::function(partial, internal)]
pub fn ScopedAggregateFieldAnnotation(
    annotation: k::Term<TypeAnnotation>, scope: k::Term<Map<BindingName, Binding>>, record_field: k::Term<Bool>,
) -> k::Term<AnnotationResolution>;

k::equations! {
    for ScopedAggregateFieldAnnotation;
    declared_record_tuple_annotation: (Annotation::Tuple(first, rest), scope, true) =>
        PrependDeclaredTupleMember(first, scope, ScopedAggregateFieldAnnotation(first, scope, true), DeclaredTupleTail(rest, scope));
    structural_aggregate_field_annotation: (annotation, scope, false) => ScopedValueAnnotation(annotation, scope);
    #[k::equation(owise)]
    other_declared_aggregate_field_annotation: (annotation, scope, true) => ScopedFormalAnnotation(annotation, scope);
}

#[k::function(partial, internal)]
pub fn DeclaredTupleTail(
    items: k::Term<AnnotationElements>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<AnnotationResolution>;

k::equations! {
    for DeclaredTupleTail;
    next_declared_tuple_member: (AnnotationItems::More(head, tail), scope) =>
        PrependDeclaredTupleMember(head, scope, ScopedAggregateFieldAnnotation(head, scope, true), DeclaredTupleTail(tail, scope));
    trailing_declared_tuple_member: (AnnotationItems::Trailing(head), scope) =>
        PrependDeclaredTupleMember(head, scope, ScopedAggregateFieldAnnotation(head, scope, true),
            ResolvedAnnotation::SourceTuple(RefMembers::End(), Members::End()));
}

#[k::equation]
fn last_declared_tuple_member(
    item: TypeAnnotation, scope: Map,
    k::term![DeclaredTupleTail(item, scope)]: k::Term<AnnotationResolution>,
) -> k::Term<AnnotationResolution> {
    PrependDeclaredTupleMember(item, scope, ScopedAggregateFieldAnnotation(item, scope, true),
        ResolvedAnnotation::SourceTuple(RefMembers::End(), Members::End()))
}

#[k::function(partial)]
fn PrependDeclaredTupleMember(
    written: k::Term<TypeAnnotation>, scope: k::Term<Map<BindingName, Binding>>,
    head: k::Term<AnnotationResolution>, tail: k::Term<AnnotationResolution>,
) -> k::Term<AnnotationResolution>;

k::equations! {
    for PrependDeclaredTupleMember;
    structural_declared_tuple_member: (written, scope, ResolvedAnnotation::Known(ty), ResolvedAnnotation::SourceTuple(rest, layout)) =>
        ResolvedAnnotation::SourceTuple(RefMembers::More(ScopedKnownTypeReference(written, ty, scope), rest), Members::More(ty, layout));
    nominal_declared_tuple_member: (_, _, ResolvedAnnotation::NamedRecord(name, fields), ResolvedAnnotation::SourceTuple(rest, layout)) =>
        ResolvedAnnotation::SourceTuple(RefMembers::More(Expected::NamedRecord(name, fields), rest),
            Members::More(AggregateType::Record(RecordFieldLayout(fields)), layout));
    enum_declared_tuple_member: (_, _, ResolvedAnnotation::DeclaredEnum(reference, shape), ResolvedAnnotation::SourceTuple(rest, layout)) =>
        ResolvedAnnotation::SourceTuple(RefMembers::More(reference, rest), Members::More(shape, layout));
    tuple_typed_declared_tuple_member: (_, _, ResolvedAnnotation::SourceTuple(members, nested), ResolvedAnnotation::SourceTuple(rest, layout)) =>
        ResolvedAnnotation::SourceTuple(RefMembers::More(Expected::Product(members), rest),
            Members::More(AggregateType::Tuple(nested), layout));
    rejected_declared_tuple_member: (_, _, rejected @ ResolvedAnnotation::Rejected(_), _) => rejected;
    unsupported_declared_tuple_member: (_, _, ResolvedAnnotation::Unsupported(), _) => ResolvedAnnotation::Unsupported();
    #[k::equation(owise)]
    earlier_accepted_declared_tuple_member: (_, _, _, tail) => tail;
}

#[k::function(partial)]
fn ValueAnnotationBinding(binding: k::Term<Binding>, retain_name: k::Term<Bool>, retain_enum: k::Term<Bool>) -> k::Term<AnnotationResolution>;

k::equations! {
    for ValueAnnotationBinding;
    source_record_annotation: (BoundName::Bound(BindingPlace::RecordDeclaration(_), Expected::NamedRecord(name, fields), _), true, _) =>
        ResolvedAnnotation::NamedRecord(name, fields);
    source_enum_formal_annotation: (BoundName::Bound(BindingPlace::EnumDeclaration(_), reference @ Expected::DeclaredEnum(_, layout, _), _), _, true) =>
        ResolvedAnnotation::DeclaredEnum(reference, layout);
    #[k::equation(owise)]
    ordinary_value_annotation: (binding, _, _) => AnnotationBinding(binding);
}

#[k::function(total, internal)]
pub fn TypeNameOccupied(
    name: k::Term<string::String>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<Bool> {
    map::in_keys(Qualified::Type(name), scope) || map::in_keys(Qualified::Abi(name), scope)
}

#[k::function(total, internal)]
pub fn DeclaredTypeBinding(ty: k::Term<ValueType>) -> k::Term<Binding> {
    BoundName::Bound(BindingPlace::Type(), Expected::Fixed(ty), false)
}

#[k::function(total, internal)]
pub fn DeclaredRecordBinding(name: k::Term<string::String>, fields: k::Term<List<SourceRecordField>>) -> k::Term<Binding> {
    BoundName::Bound(BindingPlace::RecordDeclaration(name), Expected::NamedRecord(name, fields), false)
}

#[k::function(total, internal)]
pub fn IsTypeDeclarationPlace(place: k::Term<crate::plan::Place>) -> k::Term<Bool>;

k::equations! {
    for IsTypeDeclarationPlace;
    ordinary_type_declaration: (BindingPlace::Type()) => true;
    source_record_type: (BindingPlace::RecordDeclaration(_)) => true;
    source_enum_type: (BindingPlace::EnumDeclaration(_)) => true;
    #[k::equation(owise)]
    non_type_place: (_) => false;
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
    close_empty_tail: (starstream_syntax::OpenGenericItems::EmptyTail(name)) =>
        Annotation::EmptyGenericType(name);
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

// Recover source references for the arguments of an already resolved prelude
// application. Its value layout is still the one used by the checked signature.
#[k::function(partial, internal)]
pub fn ScopedKnownTypeReference(
    annotation: k::Term<TypeAnnotation>, layout: k::Term<ValueType>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<TypeRef>;

k::equations! {
    for ScopedKnownTypeReference;
    generic_source_reference: (Annotation::GenericType(_, arguments), layout, scope) =>
        RefinePreludeReference(PreludeShape(layout), arguments, scope);
    nested_generic_source_reference: (Annotation::NestedGenericType(_, arguments), layout, scope) =>
        RefinePreludeReference(PreludeShape(layout), CloseOpenGeneric(arguments), scope);
    #[k::equation(owise)]
    ground_source_reference: (_, layout, _) => Expected::Fixed(layout);
}

#[k::function(partial)]
fn RefinePreludeReference(
    reference: k::Term<TypeRef>, arguments: k::Term<AnnotationElements>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<TypeRef>;

k::equations! {
    for RefinePreludeReference;
    source_prelude_arguments: (Expected::PreludeEnum(scheme, _), arguments, scope) =>
        Expected::PreludeEnum(scheme, SourceGenericMembers(arguments, scope));
    #[k::equation(owise)]
    other_generic_reference: (reference, _, _) => reference;
}

#[k::function(partial)]
fn SourceGenericMembers(
    arguments: k::Term<AnnotationElements>, scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<TypeRefs>;

k::equations! {
    for SourceGenericMembers;
    next_source_argument: (AnnotationItems::More(argument, rest), scope) =>
        RefMembers::More(SourceGenericMember(argument, scope), SourceGenericMembers(rest, scope));
    trailing_source_argument: (AnnotationItems::Trailing(argument), scope) =>
        RefMembers::More(SourceGenericMember(argument, scope), RefMembers::End());
}

#[k::equation]
fn last_source_argument(
    argument: TypeAnnotation, scope: Map,
    k::term![SourceGenericMembers(argument, scope)]: k::Term<TypeRefs>,
) -> k::Term<TypeRefs> {
    RefMembers::More(SourceGenericMember(argument, scope), RefMembers::End())
}

#[k::function(partial)]
fn SourceGenericMember(annotation: k::Term<TypeAnnotation>, scope: k::Term<Map<BindingName, Binding>>) -> k::Term<TypeRef> {
    SourceGenericMemberOf(ScopedAggregateFieldAnnotation(annotation, scope, true), annotation, scope)
}

#[k::function(partial)]
fn SourceGenericMemberOf(
    resolved: k::Term<AnnotationResolution>, annotation: k::Term<TypeAnnotation>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<TypeRef>;

k::equations! {
    for SourceGenericMemberOf;
    enum_source_argument: (ResolvedAnnotation::DeclaredEnum(reference, _), _, _) => reference;
    record_source_argument: (ResolvedAnnotation::NamedRecord(name, fields), _, _) =>
        Expected::NamedRecord(name, fields);
    tuple_source_argument: (ResolvedAnnotation::SourceTuple(members, _), _, _) => Expected::Product(members);
    known_source_argument: (ResolvedAnnotation::Known(layout), annotation, scope) =>
        ScopedKnownTypeReference(annotation, layout, scope);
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
) -> k::Term<AnnotationResolution> {
    QualifiedAnnotationWithOrigin(path, scope, false, false)
}

#[k::function(partial)]
fn QualifiedAnnotationWithOrigin(
    path: k::Term<starstream_syntax::QualifiedName>, scope: k::Term<Map<BindingName, Binding>>, retain_name: k::Term<Bool>, retain_enum: k::Term<Bool>,
) -> k::Term<AnnotationResolution>;

#[k::equation]
#[k::requires(map::in_keys(Qualified::Namespace(IdentifierText(prefix)), scope))]
fn known_type_namespace(
    prefix: SourceIdentifier, name: SourceIdentifier, scope: Map, retain_name: Bool, retain_enum: Bool,
    k::term![QualifiedAnnotationWithOrigin(Scope::Qualified(prefix, name), scope, retain_name, retain_enum)]: k::Term<AnnotationResolution>,
) -> k::Term<AnnotationResolution> {
    ValueAnnotationBinding(NamespaceTypeBinding(
        map::get(scope, Qualified::Namespace(IdentifierText(prefix))), IdentifierText(name)), retain_name, retain_enum)
}

#[k::equation]
#[k::requires(!map::in_keys(Qualified::Namespace(IdentifierText(prefix)), scope))]
fn unknown_type_namespace(
    prefix: SourceIdentifier, name: SourceIdentifier, scope: Map,
    k::term![QualifiedAnnotationWithOrigin(Scope::Qualified(prefix, name), scope, _, _)]: k::Term<AnnotationResolution>,
) -> k::Term<AnnotationResolution> {
    ResolvedAnnotation::Rejected("unknown-namespace")
}

k::equations! {
    for QualifiedAnnotationWithOrigin;
    #[k::equation(owise)]
    deeper_type_namespace: (_, _, _, _) => ResolvedAnnotation::Unsupported();
}

k::equations! {
    for AnnotationBinding;
    #[k::requires(IsTypeDeclarationPlace(place))]
    selected_type: (BoundName::Bound(place, Expected::Fixed(ty), _)) =>
        ResolvedAnnotation::Known(ty);
    selected_record_shape: (BoundName::Bound(BindingPlace::RecordDeclaration(_), Expected::NamedRecord(_, fields), _)) =>
        ResolvedAnnotation::Known(AggregateType::Record(RecordFieldLayout(fields)));
    selected_declared_enum_layout: (BoundName::Bound(BindingPlace::EnumDeclaration(_), Expected::DeclaredEnum(_, layout, _), _)) =>
        ResolvedAnnotation::Known(layout);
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
