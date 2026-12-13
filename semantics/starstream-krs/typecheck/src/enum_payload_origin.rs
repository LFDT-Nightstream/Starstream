//! Inspect the solved source type of an enum formal before a pattern is checked.

use crate::aggregate::{AggregateRegistry, ImportTypeScope, RegisteredAggregates, Registry};
use crate::names::IdentifierText;
use crate::parameters::{CheckScopedParameters, CheckedParameters, ParameterCheck};
use crate::plan::{Binding, BindingName, Collect, Read};
use crate::types::{Empty, Expected, Resolved, Solution, Solved, TypeRef, Types, Walk};
use k::builtin::{KSequence, Map, map, string};
use starstream_syntax::{Declaration, SourceDeclarations, SourceProgram};
use starstream_typed_ast::value_type::ValueType;

k::sorts! { EnumOriginObservation; }

#[k::constructors(sort = EnumOriginObservation, result = k::KResult, internal)]
pub enum Observation {
    #[k::syntax("#observedEnumFormal({source_type}, {layout})")]
    Formal {
        source_type: TypeRef,
        layout: ValueType,
    },
    #[k::syntax("#enumFormalUnavailable")]
    Unavailable(),
}

#[k::function(partial)]
fn ObserveRegistered(
    source: k::Term<SourceProgram>,
    routine: k::Term<string::String>,
    formal: k::Term<string::String>,
    registry: k::Term<AggregateRegistry>,
) -> k::Term<EnumOriginObservation>;

#[k::function(partial)]
fn ObserveRoutine(
    source: k::Term<SourceProgram>,
    routine: k::Term<string::String>,
    formal: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<EnumOriginObservation>;

#[k::function(partial)]
fn ObserveRoutineCandidate(
    observation: k::Term<EnumOriginObservation>,
    rest: k::Term<SourceProgram>,
    routine: k::Term<string::String>,
    formal: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<EnumOriginObservation>;

#[k::function(partial)]
fn ObserveFormal(
    parameters: k::Term<CheckedParameters>,
    formal: k::Term<string::String>,
) -> k::Term<EnumOriginObservation>;

#[k::function(partial)]
fn ObserveSolvedFormal(solution: k::Term<Solution>) -> k::Term<EnumOriginObservation>;

k::equations! {
    for ObserveRegistered;
    inspect_registered_formal: (source, routine, formal, Registry::Known(_, scope, _, [], _, _)) =>
        ObserveRoutine(source, routine, formal, scope);
    #[k::equation(owise)]
    missing_enum_registration: (_, _, _, _) => Observation::Unavailable();
}

k::equations! {
    for ObserveRoutine;
    following_enum_formal_candidate: (SourceDeclarations::More(head, rest), routine, formal, scope) =>
        ObserveRoutineCandidate(ObserveRoutine(head, routine, formal, scope), rest, routine, formal, scope);
    #[k::requires(string::eq(IdentifierText(name), routine))]
    selected_ordinary_annotated_helper: (Declaration::Function(name, parameters, _, _), routine, formal, scope) =>
        ObserveFormal(CheckScopedParameters(parameters, scope, ParameterCheck::Ready([], map::empty())), formal);
    #[k::equation(owise)]
    no_matching_enum_formal: (_, _, _, _) => Observation::Unavailable();
}

k::equations! {
    for ObserveRoutineCandidate;
    continue_enum_formal_search: (Observation::Unavailable(), rest, routine, formal, scope) =>
        ObserveRoutine(rest, routine, formal, scope);
    found_enum_formal: (observation @ Observation::Formal(_, _), _, _, _, _) => observation;
}

k::equations! {
    for ObserveFormal;
    #[k::requires(map::in_keys(formal, bindings))]
    solve_enum_formal_reference: (ParameterCheck::Ready(_, bindings), formal) =>
        ObserveSolvedFormal(Collect(Read(map::get(bindings, formal), Expected::Inferred(1)), Empty()));
    #[k::equation(owise)]
    unbound_enum_formal_name: (_, _) => Observation::Unavailable();
}

k::equations! {
    for ObserveSolvedFormal;
    solved_enum_formal_reference: (Solved::Yes(types @ Types::Substitution(bindings, _), _)) =>
        Observation::Formal(Walk(Expected::Inferred(1), bindings), Resolved(Expected::Inferred(1), types));
    unresolved_enum_formal_reference: (Solved::Error(_, _)) => Observation::Unavailable();
}

#[k::configuration]
pub struct EnumPayloadOrigins {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub observation: EnumOriginObservation,
}

impl EnumPayloadOrigins {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] source: SourceProgram,
        #[k::config_var(name = "ROUTINE", default = "choose")] routine: string::String,
        #[k::config_var(name = "FORMAL", default = "input")] formal: string::String,
    ) -> Self {
        Self {
            k: k::k![],
            observation: ObserveRegistered(
                source,
                routine,
                formal,
                RegisteredAggregates(source, "", ImportTypeScope()),
            ),
        }
    }
}
