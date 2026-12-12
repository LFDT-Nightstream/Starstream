//! Observe solved lexical uses in one selected source helper.

use crate::abi_constants::AbiConstantBindings;
use crate::aggregate::{AggregateRegistry, ImportTypeScope, RegisteredAggregates, Registry};
use crate::annotations::{AnnotationResolution, ResolvedAnnotation, ScopedAnnotation};
use crate::artifact::PlanCheckedBody;
use crate::calls::ScriptBindings;
use crate::host::{
    CatalogWithStandardEffects, LinkWitPackageImports, PackageScope, WitPackageScope,
};
use crate::names::IdentifierText;
use crate::plan::{Binding, BindingName, Collect, Mode};
use crate::schemes::{
    CheckedSchemeDeclaration, CheckedSchemeDeclarations, CheckedSchemeUse, CheckedSchemeUses,
};
use crate::types::{CheckProblem, Empty, Solution, Solved};
use k::builtin::{KSequence, List, Map, map, string};
use starstream_syntax::{Body, Declaration, SourceDeclarations, SourceProgram};
use starstream_typed_ast::value_type::AggregateType;

k::sorts! { LexicalObservation; LexicalFacts; }

#[k::constructors(sort = LexicalObservation, result = k::KResult, internal)]
pub enum Observation {
    #[k::syntax("#lexicalConstraintsCollected({uses})")]
    Collected { uses: List<CheckedSchemeUse> },
    #[k::syntax("#lexicalConstraintsRejected({problem})")]
    Rejected { problem: CheckProblem },
    #[k::syntax("#lexicalObservationUnavailable({reason})")]
    Unavailable { reason: string::String },
}

#[k::constructors(sort = LexicalFacts, result = k::KResult)]
enum Facts {
    #[k::syntax("#lexicalFacts({observation}, {declarations})")]
    Checked {
        observation: LexicalObservation,
        declarations: List<CheckedSchemeDeclaration>,
    },
}

#[k::function(partial)]
fn ObserveSource(
    source: k::Term<SourceProgram>,
    name: k::Term<string::String>,
) -> k::Term<LexicalFacts> {
    ObserveLinkedSource(
        source,
        name,
        LinkWitPackageImports(
            source,
            CatalogWithStandardEffects(map::empty()),
            PackageScope::Ready(ImportTypeScope()),
        ),
    )
}

#[k::function(partial)]
fn ObserveLinkedSource(
    source: k::Term<SourceProgram>,
    name: k::Term<string::String>,
    scope: k::Term<WitPackageScope>,
) -> k::Term<LexicalFacts>;

k::equations! {
    for ObserveLinkedSource;
    inspect_source_with_resolved_imports: (source, name, PackageScope::Ready(scope)) =>
        ObserveRegisteredSource(source, name, RegisteredAggregates(source, "", scope));
    #[k::equation(owise)]
    lexical_imports_unavailable: (_, _, _) => Facts::Checked(Observation::Unavailable("imports"), []);
}

#[k::function(partial)]
fn ObserveRegisteredSource(
    source: k::Term<SourceProgram>,
    name: k::Term<string::String>,
    registry: k::Term<AggregateRegistry>,
) -> k::Term<LexicalFacts>;

k::equations! {
    for ObserveRegisteredSource;
    registered_source_for_lexical_observation: (source, name, Registry::Known(_, scope, _, [], constants, _)) =>
        ObserveHelper(source, name, ScriptBindings(source, AbiConstantBindings(constants, "", scope)));
    #[k::equation(owise)]
    lexical_registration_unavailable: (_, _, _) => Facts::Checked(Observation::Unavailable("declaration-registration"), []);
}

#[k::function(partial)]
fn ObserveHelper(
    source: k::Term<SourceProgram>,
    name: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<LexicalFacts>;

k::equations! {
    for ObserveHelper;
    next_lexical_source_declaration: (SourceDeclarations::More(head, rest), name, scope) =>
        ObserveHelperCandidate(ObserveHelper(head, name, scope), rest, name, scope);
    #[k::requires(string::eq(IdentifierText(helper), name))]
    observe_annotated_helper: (Declaration::FunctionWithoutParameters(helper, result, body), name, scope) =>
        ObserveHelperBody(body, ScopedAnnotation(result, scope), scope);
    #[k::requires(string::eq(IdentifierText(helper), name))]
    observe_unit_helper: (Declaration::UnitFunctionWithoutParameters(helper, body), name, scope) =>
        ObserveHelperBody(body, ResolvedAnnotation::Known(AggregateType::Unit()), scope);
    #[k::equation(owise)]
    no_selected_parameterless_helper: (_, _, _) => Facts::Checked(Observation::Unavailable("parameterless-helper"), []);
}

#[k::function(partial)]
fn ObserveHelperCandidate(
    candidate: k::Term<LexicalFacts>,
    remaining: k::Term<SourceProgram>,
    name: k::Term<string::String>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<LexicalFacts>;

k::equations! {
    for ObserveHelperCandidate;
    look_at_next_lexical_declaration: (Facts::Checked(Observation::Unavailable("parameterless-helper"), _), remaining, name, scope) =>
        ObserveHelper(remaining, name, scope);
    #[k::equation(owise)]
    completed_lexical_helper_selection: (candidate, _, _, _) => candidate;
}

#[k::function(partial)]
fn ObserveHelperBody(
    body: k::Term<Body>,
    result: k::Term<AnnotationResolution>,
    scope: k::Term<Map<BindingName, Binding>>,
) -> k::Term<LexicalFacts>;

k::equations! {
    for ObserveHelperBody;
    observe_body_constraint_collection: (body, ResolvedAnnotation::Known(result), scope) =>
        ObserveSolution(Collect(PlanCheckedBody(body, result, scope, Mode::Ordinary()), Empty()));
    #[k::equation(owise)]
    lexical_result_annotation_unavailable: (_, _, _) => Facts::Checked(Observation::Unavailable("return-type"), []);
}

#[k::function(partial)]
fn ObserveSolution(solution: k::Term<Solution>) -> k::Term<LexicalFacts>;

k::equations! {
    for ObserveSolution;
    collected_source_scheme_constraints: (solution @ Solved::Yes(_, _)) =>
        Facts::Checked(Observation::Collected(CheckedSchemeUses(solution)), CheckedSchemeDeclarations(solution));
    rejected_source_scheme_constraints: (Solved::Error(problem, _)) => Facts::Checked(Observation::Rejected(problem), []);
}

#[k::configuration]
pub struct LexicalSchemeObserver {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub observation: LexicalObservation,
    #[k::cell]
    pub declarations: List<CheckedSchemeDeclaration>,
}

impl LexicalSchemeObserver {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] source: SourceProgram,
        #[k::config_var(name = "HELPER")] helper: string::String,
    ) -> Self {
        Self {
            k: k::k![ObserveSource(source, helper)],
            observation: Observation::Unavailable("pending"),
            declarations: [],
        }
    }
}

k::rules! {
    for LexicalSchemeObserver;
    publish_lexical_facts: { k: [Facts::Checked(observation, declarations)], observation: _, declarations: _ } =>
        { k: [], observation, declarations };
}
