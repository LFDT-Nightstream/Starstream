//! Consume a source AST and export a checked Starstream artifact.

use crate::abi::CollectAbis;
use crate::abi_constants::{AbiConstantBindings, AbiConstantDefinitions};
use crate::aggregate::{AggregateRegistry, ImportTypeScope, RegisteredAggregates, Registry};
use crate::calls::{ScriptBindings, SignatureError};
use crate::declaration::{
    CheckDeclaration, DeclarationCheck, DeclarationWarnings, DefinitionResult, FailureOutcome,
    FirstReason, LocateReportedDeclaration,
};
use crate::host::{
    CatalogWithStandardEffects, LinkWitPackageImports, NamedWitOutcome, PackageScope,
    WitPackageScope,
};
use crate::plan::{Binding, BindingName};
use crate::resource_flow::HasDefiniteResourceReuse;
use k::builtin::{Int, KSequence, List, Map, list, map, string};
use starstream_syntax::{SourceDeclaration, SourceDeclarations, SourceProgram, abi::AbiSignatures};
use starstream_typed_ast::host::HostSignature;
use starstream_typed_ast::value_type::ValueType;
use starstream_typed_ast::{Program, TypedProgram};

k::sorts! {
    CheckStep: k::KItem;
}

#[k::constructors(sort = CheckStep, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#startTypecheck({source})")]
    Start { source: SourceProgram },
    #[k::syntax("#registeredTypecheck({source}, {registration})")]
    Registered {
        source: SourceProgram,
        registration: AggregateRegistry,
    },
    #[k::syntax("#checkedImports({source}, {imports})")]
    ResolveImports {
        source: SourceProgram,
        imports: WitPackageScope,
    },
    #[k::syntax("#checkDeclaration({source}, {aggregate_types}, {position})")]
    Visit {
        source: SourceProgram,
        aggregate_types: Map<string::String, ValueType>,
        position: Int,
    },
    #[k::syntax("#publishCheckedDeclaration({definition})")]
    Publish { definition: DefinitionResult },
    #[k::syntax("#finishTypecheck")]
    Finish(),
    #[k::syntax("#stopTypecheck")]
    Stop(),
}

#[k::configuration]
pub struct Typecheck {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub outcome: string::String,
    #[k::cell]
    pub abis: Map<string::String, AbiSignatures>,
    #[k::cell(name = "callableBindings")]
    pub callable_bindings: Map<BindingName, Binding>,
    #[k::cell(name = "witBindings")]
    pub wit_bindings: Map<string::String, HostSignature>,
    #[k::cell]
    pub reason: string::String,
    #[k::cell(name = "typedProgram")]
    pub typed_program: TypedProgram,
    #[k::cell]
    pub warnings: List<DeclarationWarnings>,
}

impl Typecheck {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] pgm: SourceProgram,
        #[k::config_var(name = "WIT_BINDINGS", default = map::empty())] catalog: Map<
            string::String,
            HostSignature,
        >,
    ) -> Self {
        Self {
            k: k::k![Control::Start(pgm)],
            outcome: "running",
            abis: CollectAbis(pgm, map::empty()),
            callable_bindings: map::empty(),
            wit_bindings: CatalogWithStandardEffects(catalog),
            reason: "",
            warnings: [],
            typed_program: Program::Definitions([]),
        }
    }
}

k::rules! {
    for Typecheck;

    resolve_package_imports: { k: [Control::Start(pgm)], wit_bindings } => {
        k: [Control::ResolveImports(pgm, LinkWitPackageImports(pgm, wit_bindings,
            PackageScope::Ready(ImportTypeScope())))],
    };
    register_program: { k: [Control::ResolveImports(pgm, PackageScope::Ready(scope))] } => {
        k: [Control::Registered(pgm, RegisteredAggregates(pgm, "", scope))],
    };
    check_program: {
        k: [Control::Registered(pgm, Registry::Known(types, scope, _, [], constants, _))],
        callable_bindings: _, typed_program: _,
    } => {
        k: [Control::Visit(pgm, types, 0), Control::Finish()],
        callable_bindings: ScriptBindings(pgm, AbiConstantBindings(constants, "", scope)),
        typed_program: Program::Definitions(AbiConstantDefinitions(constants, "")),
    };
    invalid_declaration_signature: {
        k: [Control::Registered(_, Registry::Known(_, _, _, [SignatureError::Rejected(_, error), ..], _, _))],
        outcome: _, reason: _, typed_program: _,
    } => { k: [], outcome: "rejected", reason: error, typed_program: Program::Definitions([]) };
    invalid_named_wit_import: {
        k: [Control::ResolveImports(_, PackageScope::NamedFailure(_, error))], outcome: _, reason: _, typed_program: _,
    } => { k: [], outcome: NamedWitOutcome(error), reason: error, typed_program: Program::Definitions([]) };
    invalid_package_import: {
        k: [Control::ResolveImports(_, PackageScope::Unknown(_))], outcome: _, reason: _, typed_program: _,
    } => {
        k: [], outcome: "rejected", reason: "unknown-import-package", typed_program: Program::Definitions([]),
    };
    duplicate_package_alias: {
        k: [Control::ResolveImports(_, PackageScope::DuplicateAlias(_))], outcome: _, reason: _, typed_program: _,
    } => {
        k: [], outcome: "rejected", reason: "duplicate-module-namespace", typed_program: Program::Definitions([]),
    };
    invalid_declaration_registration: {
        k: [Control::Registered(_, Registry::Stopped(error))], outcome: _, reason: _, typed_program: _,
    } => { k: [], outcome: "rejected", reason: error, typed_program: Program::Definitions([]) };
    unsupported_declaration_registration: {
        k: [Control::Registered(_, Registry::Deferred(error))], outcome: _, reason: _, typed_program: _,
    } => { k: [], outcome: "unsupported", reason: error, typed_program: Program::Definitions([]) };

    check_sequence: {
        k: [Control::Visit(SourceDeclarations::More(head, rest), types, position), ..],
    } => { k: [Control::Visit(head, types, position), Control::Visit(rest, types, position + 1), ..] };
    check_empty_program: { k: [Control::Visit(SourceDeclarations::Empty(), _, _), ..] } => { k: [..] };
    check_single_declaration: {
        k: [Control::Visit(declaration, types, position), ..], abis, callable_bindings, wit_bindings,
    } => { k: [Control::Publish(LocateReportedDeclaration(CheckDeclaration(declaration, abis, callable_bindings, wit_bindings, types), position)), ..] }
        where declaration: SourceDeclaration;
    record_declaration_warnings: {
        k: [Control::Publish(DeclarationCheck::Reported(result, reported)), ..], warnings,
    } => { k: [Control::Publish(result), ..], warnings: list::concat(warnings, list::item(reported)) };
    record_declaration: {
        k: [Control::Publish(DeclarationCheck::Ready(definition)), ..], typed_program: Program::Definitions(definitions),
    } => { k: [..], typed_program: Program::Definitions(list::concat(definitions, list::item(definition))) };
    reject_declaration: {
        k: [Control::Publish(DeclarationCheck::Rejected(error)), ..], outcome: _, reason, typed_program: _,
    } => { k: [Control::Stop(), ..], outcome: "rejected", reason: FirstReason(reason, error), typed_program: Program::Definitions([]) };
    reject_declaration_body: {
        k: [Control::Publish(DeclarationCheck::BodyRejected(error)), ..], reason,
    } => { k: [..], reason: FirstReason(reason, crate::types::ProblemReason(error)), };
    unsupported_declaration: {
        k: [Control::Publish(DeclarationCheck::Unsupported(error)), ..], outcome: _, reason, typed_program: _,
    } => { k: [Control::Stop(), ..], outcome: FailureOutcome(reason, "unsupported"), reason: FirstReason(reason, error), typed_program: Program::Definitions([]) };
    #[k::requires(string::eq(reason, ""))]
    #[k::requires(!HasDefiniteResourceReuse("", definitions))]
    finish_program: {
        k: [Control::Finish()], outcome: _, reason, typed_program: Program::Definitions(definitions),
    } => { k: [], outcome: "completed" };
    #[k::requires(string::eq(reason, ""))]
    #[k::requires(HasDefiniteResourceReuse("", definitions))]
    reject_resource_reuse: {
        k: [Control::Finish()], outcome: _, reason, typed_program: Program::Definitions(definitions),
    } => { k: [], outcome: "rejected", reason: "consumed-resource-reuse", typed_program: Program::Definitions([]) };
    #[k::requires(string::ne(reason, ""))]
    finish_failed_program: {
        k: [Control::Finish()], outcome: _, reason, typed_program: _,
    } => { k: [], outcome: "rejected", typed_program: Program::Definitions([]) };
}

#[k::end(finished)]
#[k::requires(string::eq(outcome, "completed"))]
pub fn checked(
    outcome: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), .. }: Typecheck,
) {
}

#[k::end(refused)]
#[k::requires(string::eq(outcome, "rejected") || string::eq(outcome, "unsupported"))]
pub fn rejected(
    outcome: k::Term<string::String>,
    reason: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), reason: k::configuration::Cell(reason), .. }: Typecheck,
) -> k::Term<string::String> {
    reason
}
