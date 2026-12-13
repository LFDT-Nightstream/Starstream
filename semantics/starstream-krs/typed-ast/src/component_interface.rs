//! Plan the coordinator export names of a checked component entry.

use crate::call::{DeclarationId, Origin, SourceOrigin};
use crate::component_exports::{
    Candidate, CoordinatorCandidate, CoordinatorCandidates, ExportCandidate,
};
use crate::{Definition, Parameter, Program, TypedDefinition, TypedParameter, TypedProgram};
use k::builtin::{Bytes, Int, KSequence, List, Map, bytes, list, map, string};

k::sorts! {
    CoordinatorInterfacePlan;
    WitFormalUse;
    ExportAttribution;
    ExportCollision;
    ExportGroups;
    Observation: k::KItem;
}

#[k::constructors(sort = CoordinatorInterfacePlan, result = k::KResult, internal)]
pub enum Interface {
    #[k::syntax("#coordinatorInterface({exports})")]
    Ready { exports: List<ExportCandidate> },
    #[k::syntax("#coordinatorInterfaceConflicts({collisions})")]
    Rejected { collisions: List<ExportCollision> },
}

#[k::constructors(sort = ExportAttribution, result = k::KResult, internal)]
pub enum Attribution {
    #[k::syntax("#exportAttribution({declaration}, {origin})")]
    Source {
        declaration: DeclarationId,
        origin: SourceOrigin,
    },
}

#[k::constructors(sort = ExportCollision, result = k::KResult, internal)]
pub enum Collision {
    #[k::syntax("#componentExportConflict({spelling}, {declarations})")]
    Conflict {
        spelling: string::String,
        declarations: List<ExportAttribution>,
    },
}

#[k::constructors(sort = ExportGroups, result = k::KResult, internal)]
pub enum Groups {
    #[k::syntax("#orderedExportGroups({order}, {declarations})")]
    BySpelling {
        order: List<string::String>,
        declarations: Map<string::String, List<ExportAttribution>>,
    },
}

#[k::function(partial, internal)]
pub fn PlanCoordinatorInterface(
    candidates: k::Term<List<ExportCandidate>>,
) -> k::Term<CoordinatorInterfacePlan> {
    FinishInterface(
        candidates,
        GroupCollisions(GroupCandidates(candidates, [], map::empty())),
    )
}

#[k::function(partial)]
fn GroupCandidates(
    candidates: k::Term<List<ExportCandidate>>,
    order: k::Term<List<string::String>>,
    declarations: k::Term<Map<string::String, List<ExportAttribution>>>,
) -> k::Term<ExportGroups>;

k::equations! {
    for GroupCandidates;
    #[k::requires(!map::in_keys(spelling, declarations))]
    first_spelling: ([Candidate::Export(declaration, spelling), rest @ ..], order, declarations) =>
        GroupCandidates(rest, list::concat(order, list::item(spelling)),
            map::update(declarations, spelling, list::item(Attribution::Source(declaration, Origin::Unlocated()))));
    #[k::requires(map::in_keys(spelling, declarations))]
    later_spelling: ([Candidate::Export(declaration, spelling), rest @ ..], order, declarations) =>
        GroupCandidates(rest, order, map::update(declarations, spelling,
            list::concat(map::get(declarations, spelling), list::item(Attribution::Source(declaration, Origin::Unlocated())))));
    all_candidates: ([], order, declarations) => Groups::BySpelling(order, declarations);
}

#[k::function(partial)]
fn GroupCollisions(groups: k::Term<ExportGroups>) -> k::Term<List<ExportCollision>>;

#[k::function(total)]
fn RepeatedExport(
    spelling: k::Term<string::String>,
    declarations: k::Term<List<ExportAttribution>>,
) -> k::Term<List<ExportCollision>> {
    if list::size(declarations) > 1 {
        list::item(Collision::Conflict(spelling, declarations))
    } else {
        []
    }
}

k::equations! {
    for GroupCollisions;
    next_group: (Groups::BySpelling([spelling, rest @ ..], declarations)) =>
        list::concat(RepeatedExport(spelling, map::get(declarations, spelling)),
            GroupCollisions(Groups::BySpelling(rest, declarations)));
    all_groups: (Groups::BySpelling([], _)) => [];
}

#[k::function(total)]
fn FinishInterface(
    candidates: k::Term<List<ExportCandidate>>,
    collisions: k::Term<List<ExportCollision>>,
) -> k::Term<CoordinatorInterfacePlan>;

k::equations! {
    for FinishInterface;
    ready: (candidates, []) => Interface::Ready(candidates);
    #[k::equation(owise)]
    reject_collisions: (_, collisions) => Interface::Rejected(collisions);
}

#[k::function(total)]
fn CollisionSpellings(collisions: k::Term<List<ExportCollision>>) -> k::Term<List<string::String>>;

k::equations! {
    for CollisionSpellings;
    conflicting_spelling: ([Collision::Conflict(spelling, _), rest @ ..]) =>
        list::concat(list::item(spelling), CollisionSpellings(rest));
    all_conflicts: ([]) => [];
}

#[k::constructors(sort = WitFormalUse, result = k::KResult, internal)]
pub enum FormalUse {
    #[k::syntax("#coordinatorWitFormalUse({declaration}, {slot}, {name}, {interface}, {member})")]
    Use {
        declaration: DeclarationId,
        slot: Int,
        name: string::String,
        interface: string::String,
        member: string::String,
    },
}

#[k::function(partial)]
fn CoordinatorWitUses(
    module: k::Term<string::String>,
    checked: k::Term<TypedProgram>,
) -> k::Term<List<WitFormalUse>>;

#[k::function(partial)]
fn CoordinatorWitDeclarations(
    module: k::Term<string::String>,
    definitions: k::Term<List<TypedDefinition>>,
) -> k::Term<List<WitFormalUse>>;

#[k::function(partial)]
fn CandidateWitUses(
    candidates: k::Term<List<ExportCandidate>>,
    definition: k::Term<TypedDefinition>,
) -> k::Term<List<WitFormalUse>>;

#[k::function(partial)]
fn CoordinatorWitParameters(
    declaration: k::Term<DeclarationId>,
    parameters: k::Term<List<TypedParameter>>,
) -> k::Term<List<WitFormalUse>>;

k::equations! {
    for CoordinatorWitUses;
    checked_program_wit_uses: (module, Program::Definitions(definitions)) =>
        CoordinatorWitDeclarations(module, definitions);
}

k::equations! {
    for CoordinatorWitDeclarations;
    next_wit_declaration: (module, [definition, rest @ ..]) =>
        list::concat(CandidateWitUses(CoordinatorCandidate(module, definition), definition),
            CoordinatorWitDeclarations(module, rest));
    no_more_wit_declarations: (_, []) => [];
}

k::equations! {
    for CandidateWitUses;
    exported_wit_formals: ([Candidate::Export(declaration, _)], Definition::Script(_, parameters, _, _)) =>
        CoordinatorWitParameters(declaration, parameters);
    nonexported_wit_formals: ([], _) => [];
}

k::equations! {
    for CoordinatorWitParameters;
    imported_record_formal: (declaration, [Parameter::WitRecord(name, slot, _, interface, member), rest @ ..]) =>
        list::concat(list::item(FormalUse::Use(declaration, slot, name, interface, member)),
            CoordinatorWitParameters(declaration, rest));
    no_more_formals: (_, []) => [];
    #[k::equation(owise)]
    ordinary_formal: (declaration, [_, rest @ ..]) => CoordinatorWitParameters(declaration, rest);
}

#[k::constructors(sort = Observation, result = k::KResult)]
pub enum Request {
    #[k::syntax("plan-exports")]
    Plan(),
    #[k::syntax("#publishCoordinatorInterface")]
    Publish(),
}

#[k::configuration]
pub struct ComponentInterface {
    #[k::cell]
    pub k: KSequence,
    #[k::cell]
    pub source: Bytes,
    #[k::cell(name = "moduleId")]
    pub module_id: string::String,
    #[k::cell]
    pub checked: TypedProgram,
    #[k::cell]
    pub plan: CoordinatorInterfacePlan,
    #[k::cell(name = "witFormalUses")]
    pub wit_formal_uses: List<WitFormalUse>,
    #[k::cell(name = "collisionSpellings")]
    pub collision_spellings: List<string::String>,
    #[k::cell]
    pub outcome: string::String,
}

impl ComponentInterface {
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
            plan: Interface::Ready([]),
            wit_formal_uses: [],
            collision_spellings: [],
            outcome: "planning",
        }
    }
}

k::rules! {
    for ComponentInterface;
    plan_names: { k: [Request::Plan()], module_id, checked, plan: _ } => {
        k: [Request::Publish()], plan: PlanCoordinatorInterface(CoordinatorCandidates(module_id, checked)),
    };
    accepted_interface: {
        k: [Request::Publish()], plan: Interface::Ready(_), module_id, checked, wit_formal_uses: _, outcome: _,
    } => {
        k: [], wit_formal_uses: CoordinatorWitUses(module_id, checked), outcome: "completed",
    };
    refused_interface: {
        k: [Request::Publish()], plan: Interface::Rejected(collisions), outcome: _, collision_spellings: _,
    } => {
        k: [], outcome: "rejected", collision_spellings: CollisionSpellings(collisions),
    };
}

#[k::end(finished)]
#[k::requires(string::ne(outcome, "planning"))]
pub fn observed(
    outcome: k::Term<string::String>,
    k::cells! { outcome: k::configuration::Cell(outcome), .. }: ComponentInterface,
) {
}
