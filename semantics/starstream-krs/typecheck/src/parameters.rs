//! Resolve formal parameters and give each an activation slot.

use crate::annotations::{
    AnnotationResolution, ResolvedAnnotation, ScopedFormalAnnotation, ScopedKnownTypeReference,
};
use crate::host::{TypeOrigin, WitTypeOrigin};
use crate::names::IdentifierText;
use crate::plan::{Binding, BindingName, BindingPlace, BoundName, Place};
use crate::types::{Expected, RecordFieldLayout, TypeRef};
use k::builtin::{Bool, Int, List, Map, list, map, string};
use starstream_syntax::utxo::{UtxoFormalParameters, UtxoParameters};
use starstream_syntax::{
    FormalParameters, Parameters, PrimitiveType, SourceIdentifier, TypeAnnotation,
};
use starstream_typed_ast::value_type::{AggregateType, ValueType};
use starstream_typed_ast::{Parameter, TypedParameter};

k::sorts! { CheckedParameters; }

#[k::constructors(sort = CheckedParameters, result = k::KResult, internal)]
pub enum ParameterCheck {
    #[k::syntax("#checkedParameters({parameters}, {bindings})")]
    Ready {
        parameters: List<TypedParameter>,
        bindings: Map<BindingName, Binding>,
    },
    #[k::syntax("#rejectedParameters({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedParameters")]
    Unsupported(),
}

/// A repeated formal name is a lexical binding error after annotation resolution.
#[k::function(total, internal)]
pub fn FormalAnnotationsResolved(parameters: k::Term<CheckedParameters>) -> k::Term<Bool>;

k::equations! {
    for FormalAnnotationsResolved;
    checked_formals: (ParameterCheck::Ready(_, _)) => true;
    duplicate_formal_binding: (ParameterCheck::Rejected("duplicate-parameter")) => true;
    #[k::equation(owise)]
    unresolved_annotations: (_) => false;
}

#[k::function(partial, internal)]
pub fn CheckScopedParameters(
    source: k::Term<Parameters>,
    scope: k::Term<Map<BindingName, Binding>>,
    result: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters>;

#[k::function(partial, internal)]
pub fn AddParameter(
    name: k::Term<SourceIdentifier>,
    ty: k::Term<TypeAnnotation>,
    public: k::Term<Bool>,
    scope: k::Term<Map<BindingName, Binding>>,
    result: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters> {
    AddSourceParameter(
        name,
        ty,
        ScopedFormalAnnotation(ty, scope),
        public,
        scope,
        result,
    )
}

#[k::function(partial)]
fn AddSourceParameter(
    name: k::Term<SourceIdentifier>,
    annotation: k::Term<TypeAnnotation>,
    resolved: k::Term<AnnotationResolution>,
    public: k::Term<Bool>,
    scope: k::Term<Map<BindingName, Binding>>,
    result: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters>;

k::equations! {
    for AddSourceParameter;
    known_source_parameter: (name, annotation, ResolvedAnnotation::Known(layout), public, scope, result) =>
        AddParameterWithReference(name, layout, ScopedKnownTypeReference(annotation, layout, scope), TypeOrigin::Local(), public, result);
    #[k::equation(owise)]
    existing_resolved_parameter: (name, _, resolved, public, _, result) =>
        AddAnnotatedParameter(name, resolved, public, result);
}

k::equations! {
    for CheckScopedParameters;
    next_parameter: (FormalParameters::More(name, ty, rest), scope, parameters) =>
        CheckScopedParameters(rest, scope, AddParameter(name, ty, false, scope, parameters));
    last_parameter: (FormalParameters::Last(name, ty), scope, parameters) =>
        AddParameter(name, ty, false, scope, parameters);
    trailing_parameter: (FormalParameters::TrailingParameter(name, ty), scope, parameters) =>
        AddParameter(name, ty, false, scope, parameters);
}

#[k::function(partial, internal)]
pub fn AddAnnotatedParameter(
    name: k::Term<SourceIdentifier>,
    ty: k::Term<AnnotationResolution>,
    public: k::Term<Bool>,
    result: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters>;

k::equations! {
    for AddAnnotatedParameter;
    bound_type: (name, ResolvedAnnotation::Known(ty), public, result) =>
        AddTypedParameter(name, ty, public, result);
    named_record_formal_parameter: (name, ResolvedAnnotation::NamedRecord(record, fields, origin), public, result) =>
        AddParameterWithReference(name, AggregateType::Record(RecordFieldLayout(fields)), Expected::NamedRecord(record, fields), origin, public, result);
    declared_enum_formal_parameter: (name, ResolvedAnnotation::DeclaredEnum(reference, layout), public, result) =>
        AddParameterWithReference(name, layout, reference, TypeOrigin::Local(), public, result);
    missing_type: (_, ResolvedAnnotation::Rejected(reason), _, _) => ParameterCheck::Rejected(reason);
}

#[k::function(partial, internal)]
pub fn AddTypedParameter(
    name: k::Term<SourceIdentifier>,
    ty: k::Term<ValueType>,
    public: k::Term<Bool>,
    result: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters> {
    AddParameterWithReference(
        name,
        ty,
        Expected::Fixed(ty),
        TypeOrigin::Local(),
        public,
        result,
    )
}

#[k::function(partial)]
fn AddParameterWithReference(
    name: k::Term<SourceIdentifier>,
    ty: k::Term<ValueType>,
    reference: k::Term<TypeRef>,
    origin: k::Term<WitTypeOrigin>,
    public: k::Term<Bool>,
    result: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters>;

k::equations! {
    for AddParameterWithReference;
    prior_rejection: (_, _, _, _, _, ParameterCheck::Rejected(reason)) => ParameterCheck::Rejected(reason);
    #[k::requires(map::in_keys(IdentifierText(name), bindings))]
    duplicate_parameter: (name, _, _, _, _, ParameterCheck::Ready(_, bindings)) =>
        ParameterCheck::Rejected("duplicate-parameter");
    #[k::equation(owise)]
    bound_parameter: (name, ty, reference, origin, public, ParameterCheck::Ready(parameters, bindings)) =>
        ParameterCheck::Ready(
            list::concat(parameters, list::item(AnnotatedParameter(IdentifierText(name), list::size(parameters), ty, origin))),
            map::update(bindings, IdentifierText(name),
                BoundName::Bound(ParameterPlace(public, list::size(parameters)), reference, false)));
}

#[k::function(partial)]
fn AnnotatedParameter(
    name: k::Term<string::String>,
    slot: k::Term<Int>,
    ty: k::Term<ValueType>,
    origin: k::Term<WitTypeOrigin>,
) -> k::Term<TypedParameter>;

k::equations! {
    for AnnotatedParameter;
    ordinary_formal: (name, slot, ty, TypeOrigin::Local()) => TypedParameterOf(name, slot, ty);
    wit_record_formal: (name, slot, ty, TypeOrigin::Wit(interface, member)) =>
        Parameter::WitRecord(name, slot, ty, interface, member);
}

#[k::function(total, internal)]
pub fn ParameterPlace(public: k::Term<Bool>, slot: k::Term<Int>) -> k::Term<Place> {
    if public {
        BindingPlace::PublicArgument(slot)
    } else {
        BindingPlace::Argument(slot)
    }
}

#[k::function(partial, internal)]
pub fn TypedParameterOf(
    name: k::Term<string::String>,
    slot: k::Term<Int>,
    ty: k::Term<ValueType>,
) -> k::Term<TypedParameter>;

k::equations! {
    for TypedParameterOf;
    unit_parameter: (name, slot, AggregateType::Unit()) => Parameter::Value(name, slot, AggregateType::Unit());
    resource_parameter: (name, slot, AggregateType::Resource(declaration)) => Parameter::Resource(name, slot, declaration);
    record_parameter: (name, slot, ty @ AggregateType::Record(_)) => Parameter::Value(name, slot, ty);
    enum_parameter: (name, slot, ty @ AggregateType::Enum(_, _)) => Parameter::Value(name, slot, ty);
    tuple_parameter: (name, slot, AggregateType::Tuple(members)) => Parameter::Value(name, slot, AggregateType::Tuple(members));
    erased_utxo_parameter: (name, slot, AggregateType::AnyUtxo()) => Parameter::Value(name, slot, AggregateType::AnyUtxo());
    nominal_abi_parameter: (name, slot, ty @ AggregateType::Abi(_)) => Parameter::Value(name, slot, ty);
    token_abi_parameter: (name, slot, AggregateType::AnyToken()) => Parameter::Value(name, slot, AggregateType::AnyToken());
    concrete_token_parameter: (name, slot, ty @ AggregateType::ConcreteToken(_)) => Parameter::Value(name, slot, ty);
}

#[k::equation]
fn scalar_parameter(
    name: string::String,
    slot: Int,
    ty: PrimitiveType,
    k::term![TypedParameterOf(name, slot, ty)]: k::Term<TypedParameter>,
) -> k::Term<TypedParameter> {
    Parameter::Parameter(name, slot, ty)
}

#[k::function(partial, internal)]
pub fn CheckResourceParameters(
    source: k::Term<UtxoParameters>,
    scope: k::Term<Map<BindingName, Binding>>,
    parameters: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters>;

#[k::equation]
fn private_parameters(
    source: Parameters,
    scope: Map,
    parameters: CheckedParameters,
    k::term![CheckResourceParameters(source, scope, parameters)]: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters> {
    CheckScopedParameters(source, scope, parameters)
}

k::equations! {
    for CheckResourceParameters;
    public_last: (UtxoFormalParameters::PublicLast(name, ty), scope, parameters) =>
        AddParameter(name, ty, true, scope, parameters);
    public_trailing: (UtxoFormalParameters::PublicTrailingParameter(name, ty), scope, parameters) =>
        AddParameter(name, ty, true, scope, parameters);
    public_more: (UtxoFormalParameters::PublicMore(name, ty, rest), scope, parameters) =>
        CheckResourceParameters(rest, scope, AddParameter(name, ty, true, scope, parameters));
    private_more: (UtxoFormalParameters::PrivateMore(name, ty, rest), scope, parameters) =>
        CheckResourceParameters(rest, scope, AddParameter(name, ty, false, scope, parameters));
}

#[k::function(partial, internal)]
pub fn ParameterTypes(
    parameters: k::Term<List<TypedParameter>>,
    index: k::Term<Int>,
) -> k::Term<List<ValueType>>;

k::equations! {
    for ParameterTypes;
    #[k::requires(index < list::size(parameters))]
    parameter_types_next_parameter: (parameters, index) => list::concat(list::item(ParameterType(list::get(parameters, index))),
        ParameterTypes(parameters, index + 1));
    #[k::requires(index == list::size(parameters))]
    no_more_parameters: (parameters, index) => [];
}

#[k::function(total, internal)]
pub fn ParameterType(parameter: k::Term<TypedParameter>) -> k::Term<ValueType>;

k::equations! {
    for ParameterType;
    scalar_type: (Parameter::Parameter(_, _, ty)) => ty;
    aggregate_type: (Parameter::Value(_, _, ty)) => ty;
    wit_record_type: (Parameter::WitRecord(_, _, ty, _, _)) => ty;
    resource_type: (Parameter::Resource(_, _, declaration)) => AggregateType::Resource(declaration);
}
