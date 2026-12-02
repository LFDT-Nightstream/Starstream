//! Resolve formal parameters and give each an activation slot.

use crate::annotations::Annotated;
use crate::artifact::AsScalar;
use crate::names::IdentifierText;
use crate::plan::{Binding, BindingPlace, BoundName};
use crate::types::Expected;
use crate::validate::SupportsScalar;
use k::builtin::{List, Map, list, map, string};
use starstream_syntax::{FormalParameters, Parameters, SourceIdentifier, TypeAnnotation};
use starstream_typed_ast::{Parameter, TypedParameter};

k::sorts! { CheckedParameters; }

#[k::constructors(sort = CheckedParameters, result = k::KResult, internal)]
pub enum ParameterCheck {
    #[k::syntax("#checkedParameters({parameters}, {bindings})")]
    Ready {
        parameters: List<TypedParameter>,
        bindings: Map<SourceIdentifier, Binding>,
    },
    #[k::syntax("#rejectedParameters({reason})")]
    Rejected { reason: string::String },
    #[k::syntax("#unsupportedParameters")]
    Unsupported(),
}

#[k::function(partial, internal)]
pub fn CheckParameters(
    source: k::Term<Parameters>, result: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters>;

#[k::function(partial, internal)]
pub fn AddParameter(
    name: k::Term<SourceIdentifier>, ty: k::Term<TypeAnnotation>,
    result: k::Term<CheckedParameters>,
) -> k::Term<CheckedParameters>;

k::equations! {
    for CheckParameters;
    next_parameter: (FormalParameters::More(name, ty, rest), parameters) =>
        CheckParameters(rest, AddParameter(name, ty, parameters));
    last_parameter: (FormalParameters::Last(name, ty), parameters) =>
        AddParameter(name, ty, parameters);
}

k::equations! {
    for AddParameter;
    prior_rejection: (_, _, ParameterCheck::Rejected(reason)) => ParameterCheck::Rejected(reason);
    prior_unsupported: (_, _, ParameterCheck::Unsupported()) => ParameterCheck::Unsupported();
    #[k::requires(map::in_keys(name, bindings))]
    duplicate_parameter: (name, _, ParameterCheck::Ready(_, bindings)) =>
        ParameterCheck::Rejected("duplicate-parameter");
    #[k::requires(!map::in_keys(name, bindings) && !SupportsScalar(Annotated(ty)))]
    unsupported_type: (name, ty, ParameterCheck::Ready(_, bindings)) => ParameterCheck::Unsupported();
    #[k::requires(!map::in_keys(name, bindings) && SupportsScalar(Annotated(ty)))]
    bound_parameter: (name, ty, ParameterCheck::Ready(parameters, bindings)) =>
        ParameterCheck::Ready(
            list::concat(parameters, list::item(Parameter::Parameter(
                IdentifierText(name), list::size(parameters), AsScalar(Annotated(ty))))),
            map::update(bindings, name,
                BoundName::Bound(BindingPlace::Argument(list::size(parameters)), Expected::Fixed(Annotated(ty)), false)));
}
