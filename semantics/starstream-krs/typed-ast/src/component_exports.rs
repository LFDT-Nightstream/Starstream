//! Observe checked script identities at the component spelling boundary.

use crate::call::{DeclId, DeclKind, DeclarationId};
use crate::effect::ComponentName;
use crate::{Definition, Program, TypedDefinition, TypedProgram};
#[cfg(typed_ast_mode = "component_exports")]
use k::builtin::{Bytes, KSequence, bytes};
use k::builtin::{Int, List, list, string};

k::sorts! { ExportCandidate; }

#[k::constructors(sort = ExportCandidate, result = k::KResult, internal)]
pub enum Candidate {
    #[k::syntax("#coordinatorExportCandidate({declaration}, {spelling})")]
    Export {
        declaration: DeclarationId,
        spelling: string::String,
    },
}

#[k::function(partial, internal)]
pub fn CoordinatorCandidates(
    module: k::Term<string::String>,
    program: k::Term<TypedProgram>,
) -> k::Term<List<ExportCandidate>>;

#[k::function(partial, internal)]
pub fn CoordinatorCandidatesAt(
    module: k::Term<string::String>,
    declarations: k::Term<List<TypedDefinition>>,
    index: k::Term<Int>,
) -> k::Term<List<ExportCandidate>>;

#[k::function(partial, internal)]
pub fn CoordinatorCandidate(
    module: k::Term<string::String>,
    declaration: k::Term<TypedDefinition>,
) -> k::Term<List<ExportCandidate>>;

k::equations! {
    for CoordinatorCandidates;
    declared_program: (module, Program::Definitions(definitions)) =>
        CoordinatorCandidatesAt(module, definitions, 0);
}

k::equations! {
    for CoordinatorCandidatesAt;
    #[k::requires(index < list::size(definitions))]
    visit_declaration: (module, definitions, index) =>
        list::concat(CoordinatorCandidate(module, list::get(definitions, index)),
            CoordinatorCandidatesAt(module, definitions, index + 1));
    #[k::requires(index == list::size(definitions))]
    all_declarations: (_, definitions, index) => [];
}

k::equations! {
    for CoordinatorCandidate;
    source_coordinator: (module, Definition::Script(name, _, _, _)) =>
        list::item(Candidate::Export(DeclId::Declared(module, DeclKind::Coordinator(), name), ComponentName(name)));
    #[k::equation(owise)]
    not_coordinator: (_, _) => [];
}

#[cfg(typed_ast_mode = "component_exports")]
k::sorts! { Observation: k::KItem; }

#[cfg(typed_ast_mode = "component_exports")]
#[k::constructors(sort = Observation, result = k::KResult)]
pub enum Request {
    #[k::syntax("observe-exports")]
    Observe(),
    #[k::syntax("#publishExportSpellings")]
    Publish(),
}

#[cfg(typed_ast_mode = "component_exports")]
#[k::function(partial, internal)]
pub fn CandidateSpellings(
    candidates: k::Term<List<ExportCandidate>>,
    index: k::Term<Int>,
) -> k::Term<List<string::String>>;

#[cfg(typed_ast_mode = "component_exports")]
#[k::function(total, internal)]
pub fn Spelling(candidate: k::Term<ExportCandidate>) -> k::Term<string::String>;

#[cfg(typed_ast_mode = "component_exports")]
k::equations! {
    for CandidateSpellings;
    #[k::requires(index < list::size(candidates))]
    next_spelling: (candidates, index) =>
        list::concat(list::item(Spelling(list::get(candidates, index))), CandidateSpellings(candidates, index + 1));
    #[k::requires(index == list::size(candidates))]
    all_spellings: (candidates, index) => [];
}

#[cfg(typed_ast_mode = "component_exports")]
k::equations! {
    for Spelling;
    from_candidate: (Candidate::Export(_, spelling)) => spelling;
}

#[cfg(typed_ast_mode = "component_exports")]
#[k::configuration]
pub struct ExportCandidates {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub source: Bytes,
    #[k::cell(name = "moduleId")]
    pub module_id: string::String,
    #[k::cell]
    pub checked: TypedProgram,
    #[k::cell]
    pub candidates: List<ExportCandidate>,
    #[k::cell]
    pub spellings: List<string::String>,
    #[k::cell]
    pub outcome: string::String,
}

#[cfg(typed_ast_mode = "component_exports")]
impl ExportCandidates {
    #[k::init]
    pub fn init(
        #[k::config_var(name = "PGM", main)] pgm: Observation,
        #[k::config_var(name = "SOURCE", default = bytes::empty())] source: Bytes,
        #[k::config_var(name = "MODULE_ID")] module_id: string::String,
        #[k::config_var(name = "CHECKED")] checked: TypedProgram,
    ) -> Self {
        Self {
            k: k::k![pgm],
            source,
            module_id,
            checked,
            candidates: [],
            spellings: [],
            outcome: "observing",
        }
    }
}

#[cfg(typed_ast_mode = "component_exports")]
k::rules! {
    for ExportCandidates;
    collect_candidates: {
        k: [Request::Observe()], module_id, checked,
    } => {
        k: [Request::Publish()], candidates: CoordinatorCandidates(module_id, checked),
    };
    publish_spellings: {
        k: [Request::Publish()], candidates,
    } => {
        k: [], spellings: CandidateSpellings(candidates, 0), outcome: "completed",
    };
}

#[cfg(typed_ast_mode = "component_exports")]
#[k::end(finished)]
#[k::requires(string::eq(outcome, "completed"))]
pub fn observed(
    outcome: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), .. }: ExportCandidates,
) {
}
