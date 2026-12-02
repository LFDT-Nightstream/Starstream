//! Consume a source AST and export a checked Starstream artifact.

use crate::abi::CollectAbis;
use crate::calls::CallableBindings;
use crate::plan::Binding;
use crate::declaration::{CheckDeclaration, DeclarationCheck, DefinitionResult};
use k::builtin::{KSequence, Map, list, map, string};
use starstream_syntax::{
    SourceDeclaration, SourceDeclarations, SourceIdentifier, SourceProgram, abi::AbiSignatures,
};
use starstream_typed_ast::host::HostSignature;
use starstream_typed_ast::{Program, TypedProgram};

k::sorts! {
    CheckStep: k::KItem;
}

#[k::constructors(sort = CheckStep, result = k::KResult, internal)]
pub enum Control {
    #[k::syntax("#checkDeclaration({source})")]
    Visit { source: SourceProgram },
    #[k::syntax("#publishCheckedDeclaration({definition})")]
    Publish { definition: DefinitionResult },
    #[k::syntax("#finishTypecheck")]
    Finish(),
}

#[k::configuration]
pub struct Typecheck {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub outcome: string::String,
    #[k::cell]
    pub abis: Map<SourceIdentifier, AbiSignatures>,
    #[k::cell(name = "callableBindings")]
    pub callable_bindings: Map<SourceIdentifier, Binding>,
    #[k::cell(name = "witBindings")]
    pub wit_bindings: Map<string::String, HostSignature>,
    #[k::cell]
    pub reason: string::String,
    #[k::cell(name = "typedProgram")]
    pub typed_program: TypedProgram,
}

impl Typecheck {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] pgm: SourceProgram,
        #[k::config_var(name = "WIT_BINDINGS", default = map::empty())] catalog: Map<string::String, HostSignature>,
    ) -> Self {
        Self {
            k: k::k![Control::Visit(pgm), Control::Finish()],
            outcome: "running",
            abis: CollectAbis(pgm, map::empty()),
            callable_bindings: CallableBindings(pgm, catalog),
            wit_bindings: catalog,
            reason: "",
            typed_program: Program::Definitions([]),
        }
    }
}

k::rules! {
    for Typecheck;

    check_sequence: {
        k: [Control::Visit(SourceDeclarations::More(head, rest)), ..],
    } => { k: [Control::Visit(head), Control::Visit(rest), ..] };
    check_single_declaration: {
        k: [Control::Visit(declaration), ..], abis, callable_bindings, wit_bindings,
    } => { k: [Control::Publish(CheckDeclaration(declaration, abis, callable_bindings, wit_bindings)), ..] }
        where declaration: SourceDeclaration;
    record_declaration: {
        k: [Control::Publish(DeclarationCheck::Ready(definition)), ..], typed_program: Program::Definitions(definitions),
    } => { k: [..], typed_program: Program::Definitions(list::concat(definitions, list::item(definition))) };
    reject_declaration: {
        k: [Control::Publish(DeclarationCheck::Rejected(error)), ..], outcome: _, reason: _, typed_program: _,
    } => { k: [], outcome: "rejected", reason: error, typed_program: Program::Definitions([]) };
    unsupported_declaration: {
        k: [Control::Publish(DeclarationCheck::Unsupported(error)), ..], outcome: _, reason: _, typed_program: _,
    } => { k: [], outcome: "unsupported", reason: error, typed_program: Program::Definitions([]) };
    finish_program: {
        k: [Control::Finish()], outcome: _,
    } => { k: [], outcome: "completed" };
}

#[k::end(finished)]
#[k::requires(string::eq(outcome, "completed"))]
pub fn checked(
    outcome: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), .. }: Typecheck,
) {}

#[k::end(refused)]
#[k::requires(string::eq(outcome, "rejected"))]
pub fn rejected(
    outcome: k::Term<string::String>, reason: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), reason: k::configuration::Cell(reason), .. }: Typecheck,
) -> k::Term<string::String> {
    reason
}
